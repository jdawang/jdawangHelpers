# Edmonton property data: fetching, legal-description parsing, and matching
# building permits to parcels.

# Neighbourhood names that differ between City datasets. Applied to both sides
# of a join so permits, the property roll and the neighbourhood boundaries agree.
.edmonton_neighbourhood_crosswalk <- c(
  "WESTBROOK ESTATE" = "WESTBROOK ESTATES",
  "OLIVER" = "WÎHKWÊNTÔWIN",
  "MILLCREEK RAVINE NORTH" = "MILL CREEK RAVINE NORTH",
  "CHAPELLE AREA" = "CHAPPELLE AREA",
  "CHAPPELLE" = "CHAPPELLE AREA"
)

#' Harmonise Edmonton neighbourhood names across City datasets
#'
#' A few neighbourhoods are spelled differently in the building permit,
#' property information and neighbourhood boundary datasets. This maps the
#' known variants onto one spelling. Names it does not know pass through
#' unchanged.
#'
#' @param x Character vector of neighbourhood names (upper case, as the City
#'   publishes them).
#'
#' @return A character vector the same length as `x`.
#' @export
fix_edmonton_neighbourhood_name <- function(x) {
  x <- as.character(x)
  fixed <- unname(.edmonton_neighbourhood_crosswalk[x])
  dplyr::coalesce(fixed, x)
}

# Legal descriptions ---------------------------------------------------------

#' Parse an Edmonton legal description
#'
#' Reads the first plan/block/lot out of a legal description in either the
#' building permit format (`Plan 4661AE Blk A Lot 12`) or the assessment and
#' property information format (`Plan: 4661AE  Block: A  Lot: 12`). For
#' parcels recorded as several lots joined with `" / "`, only the first lot is
#' returned; [match_permits_to_parcels()] handles the full list.
#'
#' @param x Character vector of legal descriptions.
#'
#' @return A tibble with one row per element of `x`: `plan`, `block`, `lot`
#'   (all `NA` if the description does not have all three parts), and
#'   `lot_suffix`, `TRUE` when the lot is a number followed by a letter
#'   (`36A`), the usual sign of a subdivided lot.
#' @export
parse_edmonton_legal <- function(x) {
  m <- stringr::str_match(
    as.character(x),
    "Plan:?\\s*(\\S+)\\s+(?:Blk|Block):?\\s*(\\S+)\\s+Lots?:?\\s*(\\S+)"
  )
  tibble::tibble(
    plan = m[, 2],
    block = m[, 3],
    lot = m[, 4],
    lot_suffix = stringr::str_detect(m[, 4], "^[0-9]+[A-Za-z]$")
  )
}

#' Build a plan/block/lot join key
#'
#' @param plan,block,lot Character vectors from [parse_edmonton_legal()].
#'
#' @return A character vector, `"PLAN|BLOCK|LOT"` in upper case. Any missing
#'   component gives `NA`, never the string `"NA|NA|NA"`: otherwise every
#'   parcel with an incomplete legal description would share one key and be
#'   matched to a single arbitrary record.
#' @export
edmonton_legal_key <- function(plan, block, lot) {
  dplyr::if_else(
    is.na(plan) | is.na(block) | is.na(lot),
    NA_character_,
    paste(
      toupper(stringr::str_trim(plan)),
      toupper(stringr::str_trim(block)),
      toupper(stringr::str_trim(lot)),
      sep = "|"
    )
  )
}

#' Key for the parcel a lot was subdivided from
#'
#' Strips the trailing letter off the lot (`40A` becomes `40`), so the child
#' lots created by one subdivision share a key. Descriptions that do not parse
#' (for example condo common areas) return the raw string, so each is its own
#' family instead of all collapsing onto one key.
#'
#' @param legal_description Character vector of legal descriptions.
#'
#' @return A character vector.
#' @export
edmonton_parent_lot_key <- function(legal_description) {
  parsed <- parse_edmonton_legal(legal_description)
  lot_numeric <- stringr::str_extract(parsed$lot, "^[0-9]+")
  dplyr::if_else(
    is.na(parsed$plan) | is.na(parsed$block) | is.na(lot_numeric),
    as.character(legal_description),
    edmonton_legal_key(parsed$plan, parsed$block, lot_numeric)
  )
}

# Every plan/block/lot key a legal description covers, as a long table of
# (row, key). Handles parcels joined with " / " and lot ranges ("Lots 2-3").
legal_keys_long <- function(x, max_range = 20L) {
  x <- as.character(x)
  segments <- tibble::tibble(row = seq_along(x), legal = x) |>
    dplyr::filter(!is.na(.data$legal)) |>
    dplyr::mutate(legal = stringr::str_split(.data$legal, "\\s+/\\s+")) |>
    tidyr::unnest("legal")
  parsed <- parse_edmonton_legal(segments$legal)
  segments <- dplyr::bind_cols(
    segments["row"],
    parsed["plan"],
    parsed["block"],
    parsed["lot"]
  ) |>
    dplyr::filter(!is.na(.data$plan), !is.na(.data$block), !is.na(.data$lot))

  range <- stringr::str_match(segments$lot, "^([0-9]+)-([0-9]+)$")
  lo <- suppressWarnings(as.integer(range[, 2]))
  hi <- suppressWarnings(as.integer(range[, 3]))
  is_range <- !is.na(lo) & !is.na(hi) & hi >= lo & (hi - lo) < max_range
  segments$lot <- purrr::map2(
    segments$lot,
    seq_len(nrow(segments)),
    \(l, i) if (is_range[i]) as.character(lo[i]:hi[i]) else l
  )
  segments |>
    tidyr::unnest("lot") |>
    dplyr::transmute(
      row = .data$row,
      key = edmonton_legal_key(.data$plan, .data$block, .data$lot)
    ) |>
    dplyr::filter(!is.na(.data$key)) |>
    dplyr::distinct()
}

#' Parse a permit's civic address
#'
#' Splits an address like `"UNIT 2, 10441 - 161 STREET NW"` into house number
#' and street. An optional leading unit prefix and any letter suffix on the
#' house number (the `G` that marks a garden suite) are dropped, since the
#' City's rolls hold purely numeric house numbers.
#'
#' @param x Character vector of permit addresses.
#'
#' @return A tibble with `house_number` (character) and `street_name` (upper
#'   case), `NA` where the address does not parse.
#' @export
parse_edmonton_address <- function(x) {
  x_no_unit <- stringr::str_replace(as.character(x), "^[^,]+,\\s*", "")
  m <- stringr::str_match(x_no_unit, "^(\\d+)[A-Za-z]?\\s*-\\s*(.+)$")
  tibble::tibble(
    house_number = m[, 2],
    street_name = toupper(stringr::str_trim(m[, 3]))
  )
}

# Matching permits to parcels --------------------------------------------------

#' Match building permits to parcels
#'
#' Links each permit to one record in a property roll or assessment table,
#' trying three tiers in order and stopping at the first that gives a single
#' answer:
#'
#' 1. **legal**: the plan/block/lot key. Parcels recorded as several lots
#'    (`" / "`-joined) and permits covering a lot range (`Lots 2-3`) are
#'    expanded, so a consolidated parcel matches either spelling.
#' 2. **geo**: the nearest parcel point within `max_dist_m`, for permits whose
#'    legal description is on a plan too new for the roll or does not parse.
#' 3. **address**: house number and street name, for permits with no
#'    coordinates. Only used if `address_fallback = TRUE`.
#'
#' A permit is never matched to more than one parcel. If a lot range hits
#' several different parcels, the legal tier gives up on it and it falls
#' through to the next tier. Parcels with a `suite` value are ignored by the
#' geo and address tiers, and lose ties in the legal tier, because a suite or
#' condo unit shares its location and address with unrelated records.
#'
#' @param permits A data frame or `sf` object with `legal_description`, and
#'   optionally `address`. If `sf`, its geometry is used for the geo tier.
#' @param parcels A data frame with the column named by `parcel_id`,
#'   `legal_description`, `latitude` and `longitude` (WGS84), and optionally
#'   `house_number`, `street_name` and `suite`.
#' @param parcel_id Name of the unique parcel identifier column in `parcels`.
#'   Default `"account_number"`.
#' @param max_dist_m Maximum distance in metres for the geo tier. Default 25.
#' @param address_fallback Whether to use the address tier. Default `TRUE`.
#'
#' @return `permits` (same rows and order), plus the `parcel_id` column,
#'   `match_method` (`"legal"`, `"geo"`, `"address"` or `NA`) and
#'   `match_dist_m` (distance for geo matches, `NA` otherwise). Join further
#'   parcel attributes back on `parcel_id`.
#' @export
match_permits_to_parcels <- function(
  permits,
  parcels,
  parcel_id = "account_number",
  max_dist_m = 25,
  address_fallback = TRUE
) {
  stopifnot(
    "permits needs a legal_description column" = "legal_description" %in%
      names(permits),
    "parcels is missing required columns" = all(
      c(parcel_id, "legal_description", "latitude", "longitude") %in% names(parcels)
    )
  )
  n <- nrow(permits)
  parcels <- as.data.frame(sf::st_drop_geometry(parcels))
  parcels$.pid <- parcels[[parcel_id]]
  has_suite <- if ("suite" %in% names(parcels)) {
    !is.na(parcels$suite)
  } else {
    rep(FALSE, nrow(parcels))
  }

  result <- tibble::tibble(
    .pid = rep(parcels$.pid[NA_integer_][1], n),
    match_method = NA_character_,
    match_dist_m = NA_real_
  )

  # Tier 1: legal key -----------------------------------------------------------
  parcel_keys <- legal_keys_long(parcels$legal_description) |>
    dplyr::mutate(suite = has_suite[.data$row], .pid = parcels$.pid[.data$row]) |>
    dplyr::arrange(.data$suite) |>
    dplyr::distinct(.data$key, .keep_all = TRUE) |>
    dplyr::select("key", "parcel_pid" = ".pid")
  legal_hits <- legal_keys_long(permits$legal_description) |>
    dplyr::inner_join(parcel_keys, by = "key") |>
    dplyr::distinct(.data$row, .data$parcel_pid) |>
    dplyr::group_by(.data$row) |>
    dplyr::filter(dplyr::n() == 1L) |>
    dplyr::ungroup()
  result$.pid[legal_hits$row] <- legal_hits$parcel_pid
  result$match_method[legal_hits$row] <- "legal"

  # Tier 2: nearest parcel within max_dist_m ----------------------------------------
  if (inherits(permits, "sf")) {
    todo <- which(
      is.na(result$match_method) & !sf::st_is_empty(sf::st_geometry(permits))
    )
    pts <- parcels[
      !has_suite & !is.na(parcels$latitude) & !is.na(parcels$longitude),
      ,
      drop = FALSE
    ]
    if (length(todo) > 0 && nrow(pts) > 0) {
      crs_m <- 3776 # NAD83 / Alberta 3TM ref merid 114 W
      permit_pts <- sf::st_transform(sf::st_geometry(permits)[todo], crs_m)
      parcel_pts <- sf::st_transform(
        sf::st_as_sf(pts, coords = c("longitude", "latitude"), crs = 4326),
        crs_m
      )
      nearest <- sf::st_nearest_feature(permit_pts, parcel_pts)
      dist_m <- as.numeric(sf::st_distance(
        permit_pts,
        sf::st_geometry(parcel_pts)[nearest],
        by_element = TRUE
      ))
      ok <- dist_m <= max_dist_m
      result$.pid[todo[ok]] <- pts$.pid[nearest[ok]]
      result$match_method[todo[ok]] <- "geo"
      result$match_dist_m[todo[ok]] <- dist_m[ok]
    }
  }

  # Tier 3: civic address ---------------------------------------------------------
  if (
    address_fallback &&
      "address" %in% names(permits) &&
      all(c("house_number", "street_name") %in% names(parcels))
  ) {
    todo <- which(is.na(result$match_method))
    if (length(todo) > 0) {
      addr <- parse_edmonton_address(permits$address[todo]) |>
        dplyr::mutate(
          row = todo,
          house_number = as.character(suppressWarnings(as.numeric(.data$house_number)))
        )
      roll_addr <- tibble::tibble(
        house_number = as.character(suppressWarnings(as.numeric(parcels$house_number))),
        street_name = toupper(stringr::str_trim(parcels$street_name)),
        pid = parcels$.pid
      ) |>
        dplyr::filter(
          !has_suite,
          !is.na(.data$house_number),
          !is.na(.data$street_name)
        ) |>
        dplyr::distinct(.data$house_number, .data$street_name, .keep_all = TRUE)
      hits <- addr |>
        dplyr::filter(!is.na(.data$house_number)) |>
        dplyr::inner_join(roll_addr, by = c("house_number", "street_name"))
      result$.pid[hits$row] <- hits$pid
      result$match_method[hits$row] <- "address"
    }
  }

  permits[[parcel_id]] <- result$.pid
  permits$match_method <- result$match_method
  permits$match_dist_m <- result$match_dist_m
  permits
}

# Fetching ---------------------------------------------------------------------

# Page through a SODA3 query and return the combined tibble.
fetch_soda3 <- function(
  view_id,
  select,
  where,
  key_id,
  key_secret,
  page_size = 50000L
) {
  if (!nzchar(key_id) || !nzchar(key_secret)) {
    stop(
      "Socrata credentials not found. ",
      "Set SOCRATA_KEY_ID and SOCRATA_KEY_SECRET environment variables, ",
      "or pass key_id and key_secret explicitly."
    )
  }
  base_url <- sprintf("https://data.edmonton.ca/api/v3/views/%s/query.json", view_id)
  where_clause <- if (is.null(where)) "" else paste("WHERE", where)
  offset <- 0L
  pages <- list()
  repeat {
    query <- trimws(sprintf(
      "SELECT %s %s ORDER BY :id LIMIT %d OFFSET %d",
      paste(select, collapse = ", "),
      where_clause,
      page_size,
      offset
    ))
    resp <- httr2::request(base_url) |>
      httr2::req_auth_basic(key_id, key_secret) |>
      httr2::req_url_query(query = query) |>
      httr2::req_timeout(120) |>
      httr2::req_retry(max_tries = 3, backoff = \(i) 5) |>
      httr2::req_perform()
    page <- tibble::as_tibble(jsonlite::fromJSON(httr2::resp_body_string(resp)))
    # Drop Socrata system columns (:id, :version, :@computed_region_*).
    page <- page[, !startsWith(names(page), ":"), drop = FALSE]
    pages <- c(pages, list(page))
    if (nrow(page) < page_size) {
      break
    }
    offset <- offset + page_size
  }
  dplyr::bind_rows(pages)
}

# Numeric columns, whichever of these the query returned. house_number and
# year_built sometimes arrive as floats ("9621.0"), so they are parsed as
# numbers and house_number is turned back into a plain integer string.
coerce_property_columns <- function(df) {
  df <- dplyr::mutate(
    df,
    dplyr::across(
      dplyr::any_of(c(
        "year_built",
        "latitude",
        "longitude",
        "lot_size",
        "total_gross_area",
        "assessed_value",
        "assessment_year"
      )),
      \(v) suppressWarnings(as.numeric(v))
    )
  )
  if ("house_number" %in% names(df)) {
    df$house_number <- as.character(suppressWarnings(as.integer(as.numeric(
      df$house_number
    ))))
  }
  df
}

#' Download the City of Edmonton Property Information roll
#'
#' Fetches the Property Information (Current Calendar Year) dataset
#' (`dkk9-cj3x`) through the SODA3 API, paginating automatically. It has
#' `zoning`, `lot_size` (m^2), `total_gross_area` (m^2), `year_built` and the
#' legal description, which the assessment dataset for the current year lacks.
#' The result is cached by fetch date and the newest cache for the same query
#' is reused until `refresh = TRUE`.
#'
#' @param cache_dir Directory for cached downloads.
#' @param columns Columns to select.
#' @param where Optional SoQL `WHERE` condition without the keyword, for
#'   example `"zoning = 'RS'"`. Default `NULL` (every row).
#' @param refresh If `TRUE`, fetch again even if a cache exists.
#' @param key_id,key_secret Socrata API credentials. Default to the
#'   `SOCRATA_KEY_ID` and `SOCRATA_KEY_SECRET` environment variables.
#'
#' @return A tibble. Numeric columns are parsed as numbers and `house_number`
#'   as an integer-valued string. The path of the cache file is in
#'   `attr(, "cache_file")`.
#' @export
get_edmonton_property_information <- function(
  cache_dir,
  columns = c(
    "account_number",
    "suite",
    "house_number",
    "street_name",
    "legal_description",
    "zoning",
    "lot_size",
    "total_gross_area",
    "year_built",
    "neighbourhood",
    "latitude",
    "longitude"
  ),
  where = NULL,
  refresh = FALSE,
  key_id = Sys.getenv("SOCRATA_KEY_ID"),
  key_secret = Sys.getenv("SOCRATA_KEY_SECRET")
) {
  tag <- substr(rlang::hash(list(sort(columns), where)), 1, 8)
  pattern <- sprintf("^edmonton_property_information_%s_.*\\.rds$", tag)
  cached <- sort(list.files(cache_dir, pattern, full.names = TRUE))
  if (!refresh && length(cached) > 0) {
    out <- readRDS(utils::tail(cached, 1))
    attr(out, "cache_file") <- utils::tail(cached, 1)
    return(out)
  }
  out <- fetch_soda3("dkk9-cj3x", columns, where, key_id, key_secret) |>
    coerce_property_columns()
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  file <- file.path(
    cache_dir,
    sprintf("edmonton_property_information_%s_%s.rds", tag, Sys.Date())
  )
  saveRDS(out, file)
  attr(out, "cache_file") <- file
  out
}

#' Download Edmonton historical property assessments
#'
#' Fetches selected assessment years (2012 onward) from the Property
#' Assessment Data (Historical) dataset (`qi6a-xuwt`) through the SODA3 API.
#' Each year is cached on its own, so adding a year only downloads that year.
#' The 2012 to 2023 rolls use pre-zoning-bylaw-renewal zoning codes (`RF1`,
#' not `RS`).
#'
#' @inheritParams get_edmonton_property_information
#' @param years Integer vector of assessment years.
#'
#' @return A tibble with all requested years stacked, with `assessment_year`
#'   numeric. Numeric columns are parsed as in
#'   [get_edmonton_property_information()].
#' @export
get_edmonton_assessment_history <- function(
  cache_dir,
  years,
  columns = c(
    "account_number",
    "assessment_year",
    "suite",
    "house_number",
    "street_name",
    "legal_description",
    "zoning",
    "lot_size",
    "year_built",
    "neighbourhood_name",
    "assessed_value",
    "latitude",
    "longitude"
  ),
  refresh = FALSE,
  key_id = Sys.getenv("SOCRATA_KEY_ID"),
  key_secret = Sys.getenv("SOCRATA_KEY_SECRET")
) {
  tag <- substr(rlang::hash(sort(columns)), 1, 8)
  one_year <- function(year) {
    file <- file.path(
      cache_dir,
      sprintf("edmonton_assessment_history_%s_%d.rds", tag, year)
    )
    if (!refresh && file.exists(file)) {
      return(readRDS(file))
    }
    out <- fetch_soda3(
      "qi6a-xuwt",
      columns,
      sprintf("assessment_year = %d", as.integer(year)),
      key_id,
      key_secret
    ) |>
      coerce_property_columns()
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    saveRDS(out, file)
    out
  }
  dplyr::bind_rows(lapply(years, one_year))
}
