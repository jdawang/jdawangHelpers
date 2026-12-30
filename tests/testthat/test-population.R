test_that("clean_population_2021 harmonises names and parses counts", {
  raw <- tibble::tibble(
    neighbourhood_number = c("1150", "1030"),
    neighbourhood = c("Oliver", "Central Mcdougall "),
    total_population = c("18695", "4490"),
    ward = "O-day'min Ward"
  )
  out <- clean_population_2021(raw)
  expect_equal(out$neighbourhood, c("WÎHKWÊNTÔWIN", "CENTRAL MCDOUGALL"))
  expect_equal(out$population, c(18695L, 4490L))
})

test_that("get_edmonton_population_2021 reuses its cache without credentials", {
  dir <- withr::local_tempdir()
  cached <- tibble::tibble(neighbourhood = "DOWNTOWN", population = 12000L)
  saveRDS(cached, file.path(dir, "edmonton_population_2021.rds"))
  expect_equal(
    get_edmonton_population_2021(dir, key_id = "", key_secret = ""),
    cached
  )
})

test_that("get_edmonton_population_2021 fails clearly without credentials", {
  dir <- withr::local_tempdir()
  expect_error(get_edmonton_population_2021(dir, key_id = "", key_secret = ""))
  expect_length(list.files(dir), 0)
})
