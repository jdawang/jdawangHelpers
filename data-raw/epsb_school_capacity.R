# Run this script to refresh the EPSB school capacity data.
# Source: Edmonton Public School Division ArcGIS server (azimuth.epsb.ca),
# fetched via get_epsb_school_capacity().
#
# Writes:
#   data-raw/epsb_school_capacity.geojson  full long series, 2009-10 to 2035-36
#   data/epsb_school_capacity_2025.rda     2025-26 snapshot bundled in the package
#
# When EPSB publishes a new September count, bump last_actual_year and add a
# new epsb_school_capacity_<year> object rather than overwriting the old one.

devtools::load_all()
library(sf)

last_actual_year <- 2025L

epsb_school_capacity <- get_epsb_school_capacity(
  tempdir(),
  force_refresh = TRUE,
  last_actual_year = last_actual_year
)

st_write(
  epsb_school_capacity,
  "data-raw/epsb_school_capacity.geojson",
  delete_dsn = TRUE,
  quiet = TRUE
)

epsb_school_capacity_2025 <- epsb_school_capacity |>
  dplyr::filter(school_year == last_actual_year)

usethis::use_data(epsb_school_capacity_2025, overwrite = TRUE, compress = "xz")
