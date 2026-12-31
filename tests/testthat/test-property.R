# parse_edmonton_legal / keys -------------------------------------------------

test_that("parse_edmonton_legal reads permit and assessment formats", {
  out <- parse_edmonton_legal(c(
    "Plan 4661AE Blk A Lot 12",
    "Plan: 4661AE  Block: A  Lot: 12",
    "Plan 2221161 Blk 30 Lot 36B",
    "Plan 5765Q Blk 5 Lots 2-3"
  ))
  expect_equal(out$plan, c("4661AE", "4661AE", "2221161", "5765Q"))
  expect_equal(out$block, c("A", "A", "30", "5"))
  expect_equal(out$lot, c("12", "12", "36B", "2-3"))
  expect_equal(out$lot_suffix, c(FALSE, FALSE, TRUE, FALSE))
})

test_that("parse_edmonton_legal gives NA for incomplete or odd descriptions", {
  out <- parse_edmonton_legal(c("Plan X Lot H", "Condo Common Area (Plan X)", NA))
  expect_true(all(is.na(out$plan)))
  expect_true(all(is.na(out$lot)))
})

test_that("edmonton_legal_key is NA-safe and case-insensitive", {
  expect_equal(edmonton_legal_key("4661ae", "a", "12"), "4661AE|A|12")
  expect_true(is.na(edmonton_legal_key("X", NA, "H")))
})

test_that("edmonton_parent_lot_key groups child lots and isolates unparseable ones", {
  keys <- edmonton_parent_lot_key(c(
    "Plan 2221161 Blk 30 Lot 36A",
    "Plan 2221161 Blk 30 Lot 36B",
    "Condo Common Area (Plan X)",
    "Condo Common Area (Plan Y)"
  ))
  expect_equal(keys[1], keys[2])
  expect_equal(keys[3], "Condo Common Area (Plan X)")
  expect_false(keys[3] == keys[4])
})

test_that("legal_keys_long expands joined parcels and lot ranges", {
  out <- legal_keys_long(c(
    "Plan: P  Block: 1  Lot: 2 / Plan: P  Block: 1  Lot: 3",
    "Plan P Blk 1 Lots 2-4",
    "garbage"
  ))
  expect_equal(sort(out$key[out$row == 1]), c("P|1|2", "P|1|3"))
  expect_equal(sort(out$key[out$row == 2]), c("P|1|2", "P|1|3", "P|1|4"))
  expect_false(3 %in% out$row)
})

test_that("parse_edmonton_address strips unit prefixes and house-number letters", {
  out <- parse_edmonton_address(c(
    "10441 - 161 STREET NW",
    "UNIT 2, 9621G - 85 avenue nw",
    "no address"
  ))
  expect_equal(out$house_number, c("10441", "9621", NA))
  expect_equal(out$street_name, c("161 STREET NW", "85 AVENUE NW", NA))
})

test_that("fix_edmonton_neighbourhood_name maps both Chappelle spellings", {
  expect_equal(
    fix_edmonton_neighbourhood_name(c("CHAPELLE AREA", "CHAPPELLE", "CHAPPELLE AREA")),
    rep("CHAPPELLE AREA", 3)
  )
})

test_that("fix_edmonton_neighbourhood_name maps known variants only", {
  expect_equal(
    fix_edmonton_neighbourhood_name(c("WESTBROOK ESTATE", "GLENORA", NA)),
    c("WESTBROOK ESTATES", "GLENORA", NA)
  )
})

# match_permits_to_parcels -------------------------------------------------------

make_parcels <- function() {
  data.frame(
    account_number = c("A1", "A2", "A3", "A4", "A4s", "A6"),
    legal_description = c(
      "Plan: P  Block: 1  Lot: 1",
      "Plan: P  Block: 1  Lot: 2 / Plan: P  Block: 1  Lot: 3",
      "Plan: Q  Block: 9  Lot: 7",
      "Plan: R  Block: 2  Lot: 4",
      "Plan: R  Block: 2  Lot: 4",
      "Plan: Z  Block: 5  Lot: 8"
    ),
    suite = c(NA, NA, NA, NA, "101", NA),
    house_number = c("100", "102", "200", "300", "300", "400"),
    street_name = c(
      "1 AVENUE NW",
      "1 AVENUE NW",
      "2 STREET NW",
      "3 STREET NW",
      "3 STREET NW",
      "4 STREET NW"
    ),
    latitude = c(53.5000, 53.5010, 53.6000, 53.7000, 53.7000, 53.8000),
    longitude = rep(-113.5, 6),
    stringsAsFactors = FALSE
  )
}

make_permits <- function() {
  sf::st_sf(
    address = c(
      "100 - 1 AVENUE NW", # exact legal key
      "102 - 1 AVENUE NW", # consolidated parcel, permit spells Lots 2-3
      "999 - 9 STREET NW", # new plan, but coordinates 5 m from A3
      "400 - 4 STREET NW", # new plan, no coordinates, matches by address
      "1 - 1 STREET NW", # nothing matches
      "300 - 3 STREET NW" # legal key hits both the whole parcel and a suite row
    ),
    legal_description = c(
      "Plan P Blk 1 Lot 1",
      "Plan P Blk 1 Lots 2-3",
      "Plan NEW Blk 9 Lot 7A",
      "Plan NEW2 Blk 5 Lot 8A",
      "Plan NOPE Blk 1 Lot 1",
      "Plan R Blk 2 Lot 4"
    ),
    geometry = sf::st_sfc(
      sf::st_point(c(-113.5, 53.5000)),
      sf::st_point(c(-113.5, 53.5010)),
      sf::st_point(c(-113.5, 53.60004)),
      sf::st_point(),
      sf::st_point(c(-113.0, 54.0)),
      sf::st_point(c(-113.5, 53.7000)),
      crs = 4326
    )
  )
}

test_that("match_permits_to_parcels resolves each tier in order", {
  out <- match_permits_to_parcels(make_permits(), make_parcels())
  expect_equal(out$account_number, c("A1", "A2", "A3", "A6", NA, "A4"))
  expect_equal(out$match_method, c("legal", "legal", "geo", "address", NA, "legal"))
  expect_true(out$match_dist_m[3] > 0 && out$match_dist_m[3] <= 25)
  expect_true(all(is.na(out$match_dist_m[-3])))
})

test_that("match_permits_to_parcels keeps rows, order and geometry", {
  permits <- make_permits()
  out <- match_permits_to_parcels(permits, make_parcels())
  expect_s3_class(out, "sf")
  expect_equal(nrow(out), nrow(permits))
  expect_equal(out$address, permits$address)
})

test_that("geo tier respects max_dist_m and address tier can be disabled", {
  out <- match_permits_to_parcels(
    make_permits(),
    make_parcels(),
    max_dist_m = 1,
    address_fallback = FALSE
  )
  expect_true(is.na(out$account_number[3]))
  expect_true(is.na(out$account_number[4]))
})

test_that("a lot range hitting two different parcels is not matched by legal key", {
  parcels <- data.frame(
    account_number = c("B1", "B2"),
    legal_description = c("Plan: P  Block: 1  Lot: 2", "Plan: P  Block: 1  Lot: 3"),
    latitude = c(53.5, 53.6),
    longitude = c(-113.5, -113.5)
  )
  permits <- sf::st_sf(
    legal_description = "Plan P Blk 1 Lots 2-3",
    geometry = sf::st_sfc(sf::st_point(c(-113.0, 54.0)), crs = 4326)
  )
  out <- match_permits_to_parcels(permits, parcels, address_fallback = FALSE)
  expect_true(is.na(out$account_number))
})

test_that("match_permits_to_parcels works on plain data frames and a custom id", {
  parcels <- make_parcels()
  names(parcels)[names(parcels) == "account_number"] <- "pid"
  permits <- sf::st_drop_geometry(make_permits())
  out <- match_permits_to_parcels(permits, parcels, parcel_id = "pid")
  expect_equal(out$pid, c("A1", "A2", NA, "A6", NA, "A4"))
  expect_equal(out$match_method, c("legal", "legal", NA, "address", NA, "legal"))
})

test_that("match_permits_to_parcels checks its inputs", {
  expect_error(
    match_permits_to_parcels(data.frame(x = 1), make_parcels()),
    "legal_description"
  )
  expect_error(
    match_permits_to_parcels(make_permits(), make_parcels()[, -1]),
    "required columns"
  )
})

# Fetching ---------------------------------------------------------------------

test_that("get_edmonton_property_information reuses its cache without credentials", {
  dir <- withr::local_tempdir()
  cols <- c("account_number", "lot_size")
  tag <- substr(rlang::hash(list(sort(cols), NULL)), 1, 8)
  cached <- tibble::tibble(account_number = "1", lot_size = 500)
  saveRDS(
    cached,
    file.path(dir, sprintf("edmonton_property_information_%s_2026-01-01.rds", tag))
  )
  out <- get_edmonton_property_information(
    dir,
    columns = cols,
    key_id = "",
    key_secret = ""
  )
  expect_equal(out$lot_size, 500)
})

test_that("fetching without a cache and without credentials fails clearly", {
  dir <- withr::local_tempdir()
  expect_error(
    get_edmonton_property_information(dir, key_id = "", key_secret = ""),
    "Socrata credentials"
  )
  expect_error(
    get_edmonton_assessment_history(dir, 2024, key_id = "", key_secret = ""),
    "Socrata credentials"
  )
})

test_that("coerce_property_columns parses floats and house numbers", {
  out <- coerce_property_columns(tibble::tibble(
    house_number = c("9621.0", "12"),
    year_built = c("2014.0", NA),
    lot_size = "350.5"
  ))
  expect_equal(out$house_number, c("9621", "12"))
  expect_equal(out$year_built, c(2014, NA))
  expect_equal(out$lot_size, c(350.5, 350.5))
})
