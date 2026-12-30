# ridership/workbench/data.R
# What the map reads, and nothing it writes: the pipeline's final tables in ridership/data/final/ as they are (every
# recovery table has a time_of_day column; calendar years and the last 12 months are station_year, nta_year and
# system_year), the 2020 neighborhood boundaries, and the subway lines and station routes.

suppressPackageStartupMessages({
  library(DBI); library(duckdb); library(data.table); library(here); library(sf)
})

fd <- function(...) here("ridership", "data", "final", ...)
con <- dbConnect(duckdb(shared_home = FALSE))
qp <- function(sql, ...) as.data.table(dbGetQuery(con, sql, params = unname(list(...))))
pq <- function(name) qp(sprintf("SELECT * FROM read_parquet('%s')", fd(paste0(name, ".parquet"))))

# ---- Tables --------------------------------------------------------------------------------------
stations   <- pq("station_complex")[transit_mode == "subway"]
st_summary <- pq("station_summary")
st_month   <- pq("station_month")
st_base    <- pq("station_baseline")
sys_month  <- pq("system_month")
st_year    <- pq("station_year")
nta_year   <- pq("nta_year")
sys_year   <- pq("system_year")
nta_sum    <- pq("nta_summary")
nta_mon    <- pq("nta_month")
closures   <- pq("closure_run")[transit_mode == "subway" & long_closure == TRUE]
calendar   <- pq("calendar")
# Subway lines for orientation, one per route, and each station's daytime routes with their GTFS
# colors, for the route bullets (17_subway_lines.R; display only).
subway_lines   <- st_read(fd("subway_lines.geojson"), quiet = TRUE)
station_routes <- pq("station_routes")
# The stations that work disrupted in 2019, with the note their card shows, and how many days each station
# was shut in 2019 and in the last 12 months (scripts/10_recovery.R).
st_mark <- pq("station_mark")
st_shut <- pq("station_days_shut")

MONTHS <- sort(unique(sys_month$ym))
LATEST_12 <- tail(MONTHS, 12)
BOROUGHS <- c("Bronx", "Brooklyn", "Manhattan", "Queens")
# Calendar years from 2020; the latest is the last 12 months (scripts/10_recovery.R).
YEARS <- sort(unique(sys_year$year))
YEAR_MONTHS <- function(y) if (y == max(YEARS)) LATEST_12 else MONTHS[substr(MONTHS, 1, 4) == as.character(y)]
# The share of the MTA's 2019 riders that the hourly file is missing.
MISSING_2019 <- 1 - pq("station_riders")[year == 2019, sum(riders)] /
  (365 * sys_year[year == max(YEARS) & time_of_day == "all_day" & day_type == "all_days", avg_daily_entries_2019])
MISSING_2019_RIDERS <- MISSING_2019 / (1 - MISSING_2019) * pq("station_riders")[year == 2019, sum(riders)]
# How many points high that makes times of day read, for the whole subway: the day's recovery from the hourly file
# in both years, less the recovery over the MTA's published 2019. Rush hours and off-peak together are the whole
# day.
READS_HIGH <- sapply(c("weekday", "weekend"), function(d) { s <- sys_year[year == max(YEARS) & day_type == d]
  100 * (s[time_of_day %in% c("rush", "off_peak"), sum(avg_daily_entries) / sum(avg_daily_entries_2019)] -
    s[time_of_day == "all_day", recovery]) })
# Times of day the pipeline computes that the map offers (rush = AM + PM peak).
TOD_CHOICES <- c("All day" = "all_day", "Rush hours" = "rush", "AM rush" = "am_peak", "PM rush" = "pm_peak")
TOD_CHOICES <- TOD_CHOICES[TOD_CHOICES %in% unique(sys_month$time_of_day)]
TOD_NOTE <- c(all_day = "", rush = "6–10 am and 4–8 pm", am_peak = "6–10 am", pm_peak = "4–8 pm")
# Hours in each time of day, read from the query that pulled the entries (sql/soql/station_day_period.soql),
# so the per-hour comparison uses exactly the boundaries the data was grouped by: each period runs from the
# previous boundary to its own, the last ("true") to midnight. Rush = AM + PM rush; off-peak = the other
# three (scripts/10_recovery.R).
TOD_HOURS <- local({
  q <- readLines(here("ridership", "sql", "soql", "station_day_period.soql"))
  m <- regmatches(q, regexec("date_extract_hh\\(transit_timestamp\\) < ([0-9]+), '([a-z_]+)'", q))
  m <- do.call(rbind, m[lengths(m) == 3])
  last <- unlist(regmatches(q, regexec("true, '([a-z_]+)'", q)))
  if (is.null(m) || length(last) != 2) stop("Couldn't read the time-of-day boundaries from station_day_period.soql")
  h <- setNames(diff(c(0, as.integer(m[, 2]), 24)), c(m[, 3], last[2]))
  c(h, rush = sum(h[c("am_peak", "pm_peak")]), off_peak = sum(h[c("midday", "evening", "overnight")]), all_day = sum(h))
})


# ---- Map geometry --------------------------------------------------------------------------------
# NTA boundaries, simplified in EPSG:2263 (30 ft) for drawing, then to EPSG:4326 for leaflet.
nta_shapes <- local({
  g <- st_read(here("ridership", "data", "raw", "reference", "nta2020.geojson"), quiet = TRUE)
  g <- st_transform(g, 2263)
  g <- st_simplify(g, preserveTopology = TRUE, dTolerance = 30)
  g <- st_transform(g, 4326)
  g <- g[, c("nta2020", "ntaname", "boroname", "ntatype")]
  names(g)[1:4] <- c("nta_code", "nta_name", "borough", "nta_type")
  g
})
# Where the map writes place names: each neighborhood's name at a point inside it (point on surface,
# in EPSG:2263), and each borough's name inside its largest piece of land.
place_labels <- local({
  g <- st_read(here("ridership", "data", "raw", "reference", "nta2020.geojson"), quiet = TRUE) |> st_transform(2263)
  nta_pt <- st_transform(st_point_on_surface(st_geometry(g)), 4326)
  nta <- data.table(name = g$ntaname, type = g$ntatype, lng = st_coordinates(nta_pt)[, 1],
    lat = st_coordinates(nta_pt)[, 2])
  boro <- rbindlist(lapply(split(g, g$boroname), function(b) {
    u <- st_cast(st_union(st_make_valid(b)), "POLYGON")
    big <- u[which.max(st_area(u))]
    p <- st_coordinates(st_transform(st_point_on_surface(big), 4326))
    data.table(name = b$boroname[1], lng = p[1, 1], lat = p[1, 2])
  }))
  list(nta = nta, borough = boro)
})
