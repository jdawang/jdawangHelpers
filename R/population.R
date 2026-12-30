# Edmonton population data.

#' Download Edmonton's 2021 census population by neighbourhood
#'
#' Fetches the 2021 Federal Census: Population dataset (`eg3i-f4bj`) through
#' the SODA3 API. It has Statistics Canada's 2021 Census total population,
#' fitted to the City's neighbourhood boundaries. The result is cached and
#' reused until `refresh = TRUE`.
#'
#' These totals differ from the City's Neighbourhood Profiles dashboard, whose
#' counts are based on the 25% long-form sample.
#'
#' @inheritParams get_edmonton_property_information
#'
#' @return A tibble with one row per neighbourhood: `neighbourhood_number`
#'   (character), `neighbourhood` (upper case, harmonised with
#'   [fix_edmonton_neighbourhood_name()]), `population` and `ward`. Places the
#'   City does not publish, such as the University of Alberta, have no row.
#' @source <https://data.edmonton.ca/Census/2021-Federal-Census-Population/eg3i-f4bj>
#' @export
get_edmonton_population_2021 <- function(
    cache_dir,
    refresh = FALSE,
    key_id = Sys.getenv("SOCRATA_KEY_ID"),
    key_secret = Sys.getenv("SOCRATA_KEY_SECRET")) {
  file <- file.path(cache_dir, "edmonton_population_2021.rds")
  if (!refresh && file.exists(file)) {
    return(readRDS(file))
  }
  columns <- c("neighbourhood_number", "neighbourhood", "total_population", "ward")
  out <- fetch_soda3("eg3i-f4bj", columns, NULL, key_id, key_secret) |>
    clean_population_2021()
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(out, file)
  out
}

clean_population_2021 <- function(df) {
  dplyr::transmute(
    tibble::as_tibble(df),
    neighbourhood_number = as.character(.data$neighbourhood_number),
    neighbourhood = fix_edmonton_neighbourhood_name(
      stringr::str_to_upper(stringr::str_squish(.data$neighbourhood))
    ),
    population = as.integer(.data$total_population),
    ward = .data$ward
  )
}
