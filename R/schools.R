EPSB_ARCGIS_BASE <- "https://azimuth.epsb.ca/server/rest/services/Hosted"
EPSB_ACU_LAYER <- "FC_Schools_ACUTimeSeries2009to2032_v01/FeatureServer/147"
EPSB_CURRENT_LAYER <- "Schools_Current/FeatureServer/62"

# ArcGIS Server often reports overload as HTTP 200 with a JSON body like
# {"error":{"code":503,...}}, so check the body as well as the status.
arcgis_is_transient <- function(resp) {
  if (httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)) {
    return(TRUE)
  }
  body <- httr2::resp_body_string(resp)
  grepl('^\\s*\\{\\s*"error"\\s*:\\s*\\{\\s*"code"\\s*:\\s*(429|50[0234])', body)
}

# Page through an ArcGIS FeatureServer layer query and return a combined sf
# object in EPSG:4326. Stops when a page comes back short or empty.
fetch_arcgis_geojson <- function(
  layer_url,
  where = "1=1",
  out_fields = "*",
  order_by = "objectid",
  page_size = 2000L
) {
  pages <- list()
  offset <- 0L
  repeat {
    resp <- httr2::request(paste0(layer_url, "/query")) |>
      httr2::req_url_query(
        where = where,
        outFields = paste(out_fields, collapse = ","),
        orderByFields = order_by,
        outSR = 4326,
        f = "geojson",
        resultOffset = offset,
        resultRecordCount = page_size
      ) |>
      httr2::req_timeout(120) |>
      httr2::req_retry(
        max_tries = 4,
        backoff = \(i) 5 * i,
        is_transient = arcgis_is_transient
      ) |>
      httr2::req_perform()
    httr2::resp_check_status(resp)

    body <- httr2::resp_body_string(resp)
    # ArcGIS reports query errors as HTTP 200 with an "error" member.
    if (grepl('^\\s*\\{\\s*"error"', body)) {
      stop("ArcGIS query failed for ", layer_url, ": ", body)
    }

    tmp <- tempfile(fileext = ".geojson")
    writeLines(body, tmp)
    page <- sf::read_sf(tmp, quiet = TRUE)
    unlink(tmp)

    if (nrow(page) == 0) {
      break
    }
    pages[[length(pages) + 1L]] <- page
    if (nrow(page) < page_size) {
      break
    }
    offset <- offset + page_size
  }
  if (length(pages) == 0) {
    stop("ArcGIS query returned no features for ", layer_url)
  }
  dplyr::bind_rows(pages)
}

#' Download Edmonton Public Schools capacity, enrolment and growth control data
#'
#' Builds a geocoded, long-format (one row per school per school year) dataset
#' of Edmonton Public School Division (EPSB) school capacity, used and open
#' seats, utilization, and Growth Control Model status. Data come from two
#' public layers on EPSB's ArcGIS server and are cached to disk:
#'
#' * **Capacity and enrolment** (`FC_Schools_ACUTimeSeries2009to2032_v01`):
#'   net capacity and adjusted enrolment per school from 2009-10 through
#'   2035-36. Years after `last_actual_year` are EPSB projections from the
#'   Ten-Year Facilities Plan.
#' * **Growth control status** (`Schools_Current`): Growth Control Model level,
#'   enrolment limit, closed-boundary and lottery flags, and neighbourhood /
#'   planning-sector names. These describe the *current* school year
#'   (2026-27 as of December 2026) and are repeated on every year's row; they
#'   are not historical. The capacity layer carries its own stale copy of the
#'   GCM fields, which is deliberately ignored.
#'
#' Enrolment is Alberta Education's *adjusted* enrolment, in which each
#' kindergarten student counts as 0.5 because kindergarten is half-day. It is
#' the same figure EPSB uses for its utilization rate.
#'
#' Growth Control Model levels (see
#' <https://epsb.ca/schools/register/growthcontrolmodel/>):
#' 1. Open boundaries; space for students from outside the attendance area.
#' 2. Nearing capacity; the attendance area may be closed so only resident
#'    students from the designated area (and siblings) can enrol.
#' 3. At capacity; a lottery is used for new resident students from the
#'    attendance area, with overflow directed to another school.
#'
#' Schools in the capacity layer that are not in the current-schools layer are
#' kept with `NA` growth control fields. These are schools closed in
#' consolidations before 2021-22, and planned schools that appear only in
#' projected years and carry placeholder school numbers (9996-9999). District-
#' wide special-program sites with no attendance area (e.g. Alberta School for
#' the Deaf, amiskwaciy Academy) are also outside the Growth Control Model and
#' have `NA` levels. Outreach, hospital and continuing-education sites have no
#' capacity data and are not included.
#'
#' @param cache_dir Path to a local directory for caching downloaded data.
#'   Cache file is named `epsb_school_capacity.rds`.
#' @param force_refresh If `TRUE`, re-downloads even if a cached file exists.
#'   Default `FALSE`.
#' @param last_actual_year Starting calendar year of the most recent school
#'   year with actual (September count) enrolment; later years are flagged as
#'   projected. Bump this each fall once EPSB updates the layer.
#'
#' @return An `sf` object with POINT geometry (CRS 4326) and columns
#'   `epsb_school_number`, `abed_school_number`, `school_name`, `school_type`,
#'   `grades`, `address`, `schyr`, `school_year`, `projected`, `net_capacity`,
#'   `used_seats`, `open_seats` (negative when over capacity), `utilization`
#'   (proportion; `NA` when capacity is zero), `gcm_level`,
#'   `gcm_enrolment_limit`, `closed_boundaries`, `closed_boundary_grades`,
#'   `lottery`, `lottery_overflow_school`, `epsb_neighbourhood`,
#'   `coe_neighbourhood`, and `epsb_planning_sector`. Key columns have a
#'   `label` attribute for use as default ggplot2 axis titles.
#' @source <https://azimuth.epsb.ca/server/rest/services/Hosted/FC_Schools_ACUTimeSeries2009to2032_v01/FeatureServer/147>,
#'   <https://azimuth.epsb.ca/server/rest/services/Hosted/Schools_Current/FeatureServer/62>
#' @export
get_epsb_school_capacity <- function(
  cache_dir,
  force_refresh = FALSE,
  last_actual_year = 2025L
) {
  cache_file <- file.path(cache_dir, "epsb_school_capacity.rds")
  if (!force_refresh && file.exists(cache_file)) {
    return(readr::read_rds(cache_file))
  }

  acu <- fetch_arcgis_geojson(
    file.path(EPSB_ARCGIS_BASE, EPSB_ACU_LAYER),
    out_fields = c(
      "objectid",
      "epsb_school_number_n",
      "abed_school_number_t",
      "school_name",
      "school_type",
      "grades",
      "address",
      "schyr",
      "net_capacity",
      "adj_total_enrol"
    )
  )
  current <- fetch_arcgis_geojson(
    file.path(EPSB_ARCGIS_BASE, EPSB_CURRENT_LAYER),
    out_fields = c(
      "objectid",
      "epsb_school_number_n",
      "gcm_level",
      "gcm_enrlmntlimit",
      "closedboundaries_yn",
      "closedboundaries_grades",
      "lottery_yn",
      "lottery_ovrflw_school_name",
      "epsb_nbhd_name",
      "coe_nbhd_name",
      "epsb_plngsector2020_name"
    )
  ) |>
    sf::st_drop_geometry() |>
    dplyr::select(-"objectid")

  dupes <- current$epsb_school_number_n[duplicated(current$epsb_school_number_n)]
  if (length(dupes) > 0) {
    stop(
      "Duplicate school numbers in the current-schools layer: ",
      paste(unique(dupes), collapse = ", ")
    )
  }

  unmatched <- setdiff(acu$epsb_school_number_n, current$epsb_school_number_n)
  if (length(unmatched) > 0) {
    message(
      length(unmatched),
      " school(s) in the capacity layer are not in the ",
      "current-schools layer (closed schools, or planned schools with ",
      "placeholder numbers); their growth control fields are NA."
    )
  }

  result <- acu |>
    dplyr::left_join(current, by = "epsb_school_number_n") |>
    dplyr::mutate(
      school_name = stringr::str_squish(.data$school_name),
      school_year = as.integer(substr(.data$schyr, 1, 4)),
      projected = .data$school_year > last_actual_year,
      open_seats = .data$net_capacity - .data$adj_total_enrol,
      utilization = dplyr::if_else(
        !is.na(.data$net_capacity) & .data$net_capacity > 0,
        .data$adj_total_enrol / .data$net_capacity,
        NA_real_
      ),
      closed_boundaries = as.logical(.data$closedboundaries_yn),
      lottery = as.logical(.data$lottery_yn)
    ) |>
    dplyr::select(
      epsb_school_number = "epsb_school_number_n",
      abed_school_number = "abed_school_number_t",
      "school_name",
      "school_type",
      "grades",
      "address",
      "schyr",
      "school_year",
      "projected",
      "net_capacity",
      used_seats = "adj_total_enrol",
      "open_seats",
      "utilization",
      "gcm_level",
      gcm_enrolment_limit = "gcm_enrlmntlimit",
      "closed_boundaries",
      closed_boundary_grades = "closedboundaries_grades",
      "lottery",
      lottery_overflow_school = "lottery_ovrflw_school_name",
      epsb_neighbourhood = "epsb_nbhd_name",
      coe_neighbourhood = "coe_nbhd_name",
      epsb_planning_sector = "epsb_plngsector2020_name"
    ) |>
    dplyr::arrange(.data$school_name, .data$school_year)

  labels <- c(
    school_year = "School year",
    net_capacity = "Net capacity",
    used_seats = "Used seats (adjusted enrolment)",
    open_seats = "Open seats",
    utilization = "Utilization",
    gcm_level = "Growth control level",
    gcm_enrolment_limit = "Growth control enrolment limit"
  )
  for (col in names(labels)) {
    attr(result[[col]], "label") <- labels[[col]]
  }

  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  readr::write_rds(result, cache_file)
  result
}
