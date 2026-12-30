# mta_holidays.R: the days the MTA leaves out of its weekday and weekend averages. Sourced by 10_recovery.R.
# They are New Year's Day, Presidents' Day, Memorial Day, July 4, Labor Day, Thanksgiving and Christmas, and the Friday
# before or Monday after when January 1, July 4 or December 25 falls on a weekend.
mta_holiday <- function(day) {
  d <- as.POSIXlt(day); md <- format(day, "%m-%d"); m <- d$mon + 1L; dom <- d$mday; dow <- d$wday      # 0 = Sunday
  named <- md %in% c("01-01", "07-04", "12-25") | (m == 2 & dow == 1 & dom >= 15 & dom <= 21) |
    (m == 5 & dow == 1 & dom >= 25) |
    (m == 9 & dow == 1 & dom <= 7) | (m == 11 & dow == 4 & dom >= 22 & dom <= 28)
  y <- unique(d$year + 1900L)
  y <- c(y, max(y) + 1L)
  fixed <- as.Date(paste0(rep(y, each = 3), c("-01-01", "-07-04", "-12-25"))); w <- as.integer(format(fixed, "%u"))
  named | day %in% c(fixed[w == 6] - 1, fixed[w == 7] + 1)
}
