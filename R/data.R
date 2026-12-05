#' Edmonton Public Schools capacity and growth control snapshot, 2025-26
#'
#' One point per Edmonton Public School Division school with 2025-26 capacity,
#' used and open seats and utilization (from the September 2025 count), joined
#' to each school's Growth Control Model status for 2026-27. Built by
#' `data-raw/epsb_school_capacity.R` from [get_epsb_school_capacity()]; see
#' that function for the full time series, including projections to 2035-36.
#'
#' Used seats are Alberta Education *adjusted* enrolment, in which each
#' kindergarten student counts as 0.5. Division-wide utilization is 89.5%.
#'
#' Growth Control Model levels:
#' 1. Open boundaries; space for students from outside the attendance area.
#' 2. Nearing capacity; the attendance area may be closed to students from
#'    outside it.
#' 3. At capacity; a lottery is used for new resident students, with overflow
#'    directed to another school.
#'
#' District-wide special-program sites with no attendance area have `NA`
#' growth control fields.
#'
#' @format An `sf` object with 213 rows, POINT geometry in EPSG:4326, and:
#' \describe{
#'   \item{epsb_school_number}{EPSB school number (join key).}
#'   \item{abed_school_number}{Alberta Education school code.}
#'   \item{school_name, school_type, grades, address}{School descriptors.
#'     `school_type` is EL (elementary), EJ (elementary-junior high), JR
#'     (junior high), SR (senior high), JS (junior-senior high), EJS (K-12)
#'     or SP (special program).}
#'   \item{schyr, school_year}{School year as `"2025-26"` and its starting
#'     calendar year (2025).}
#'   \item{projected}{Always `FALSE` here (actual September count).}
#'   \item{net_capacity}{Net building capacity in student spaces.}
#'   \item{used_seats}{Adjusted enrolment.}
#'   \item{open_seats}{`net_capacity - used_seats`; negative when over
#'     capacity.}
#'   \item{utilization}{`used_seats / net_capacity`.}
#'   \item{gcm_level}{Growth Control Model level for 2026-27 (1, 2 or 3).}
#'   \item{gcm_enrolment_limit}{Enrolment limit set under the Growth Control
#'     Model.}
#'   \item{closed_boundaries, closed_boundary_grades}{Whether the attendance
#'     area is closed to students from outside it, and for which grades.}
#'   \item{lottery, lottery_overflow_school}{Whether new resident students are
#'     placed by lottery, and the school overflow students are directed to.}
#'   \item{epsb_neighbourhood, coe_neighbourhood, epsb_planning_sector}{EPSB
#'     and City of Edmonton neighbourhood names and EPSB planning sector.}
#' }
#' @source Edmonton Public School Division, fetched 2026-12-05 from
#'   <https://azimuth.epsb.ca/server/rest/services/Hosted/FC_Schools_ACUTimeSeries2009to2032_v01/FeatureServer/147>
#'   and
#'   <https://azimuth.epsb.ca/server/rest/services/Hosted/Schools_Current/FeatureServer/62>.
"epsb_school_capacity_2025"
