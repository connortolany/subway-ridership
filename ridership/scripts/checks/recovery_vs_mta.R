# recovery_vs_mta.R: checks the finished recovery tables against the MTA's published figures. Run by
# run_pipeline.sh.
# The map divides riders from the hourly file by the MTA's published 2019 averages. Nothing in it is matched to any
# other published figure, so every other one is a real test:
# "Not used" means the figure played no part. "Second calculation" means the same number worked out by separate code.
# It reads only what the map reads, the MTA's tables in ridership/reference/, and the raw station-days, not
# anything 10_recovery.R kept in memory.
# Writes ridership/data/final/recovery_vs_mta.parquet and ridership/notes/method_checks/recovery_vs_mta.csv. Run
# from the repository's top folder: Rscript ridership/scripts/checks/recovery_vs_mta.R
suppressPackageStartupMessages({library(data.table); library(duckdb)}); options(width = 190)
FINAL <- "ridership/data/final"
mem <- dbConnect(duckdb(shared_home = FALSE))
r <- function(x) as.data.table(dbGetQuery(mem, sprintf("SELECT * FROM read_parquet('%s/%s.parquet')", FINAL, x)))
con <- dbConnect(duckdb(shared_home = FALSE), "ridership/data/ridership.duckdb", read_only = TRUE)
q <- function(x) as.data.table(dbGetQuery(con, x))
off <- q("SELECT ym, official_monthly_subway AS official FROM validation_official_monthly")
sy <- r("system_year"); now <- max(sy$year); sy12 <- sy[year == now & time_of_day == "all_day"]
first <- sy12$first_month[1]
last <- sy12$last_month[1]; DAYS <- c(weekday = "weekdays", weekend = "weekends", all_days = "all days")
L <- list(); add <- function(check, how, result) L[[length(L) + 1]] <<- data.table(check, how, result)
pct <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d), "%")
n <- function(x) formatC(x, format = "d", big.mark = ",")
mdays <- function(ym) as.integer(as.Date(format(as.Date(paste0(ym, "-01")) + 32, "%Y-%m-01")) -
  as.Date(paste0(ym, "-01")))

# --- the whole subway, against the MTA's monthly totals ---
a <- off[ym >= first & ym <= last]; b <- off[ym %like% "^2019"]; stopifnot(nrow(a) == 12, nrow(b) == 12)
add("The whole subway, all days, last 12 months", "Not used", sprintf("%s on the map, %s from the MTA's monthly totals",
  pct(sy12[day_type == "all_days", recovery], 2),
  pct((a[, sum(official)] / sum(mdays(a$ym))) / (b[, sum(official)] / 365), 2)))
raw12 <- q(sprintf("SELECT sum(entries)::DOUBLE AS e FROM station_day_status WHERE transit_mode = 'subway' AND ym BETWEEN '%s' AND '%s'", first, last))$e
add("Riders in the last 12 months, whole subway", "Not used", sprintf("%s on the map, %s in the MTA's monthly totals",
  n(round(raw12)), n(round(a[, sum(official)]))))
m <- merge(r("system_month")[time_of_day == "all_day" & day_type == "all_days", .(ym, month, copy = recovery)], off,
  by = "ym")[b[, .(month = as.integer(substr(ym, 6, 7)), o19 = official, d19 = mdays(ym))], on = "month"][,
  published := (official / mdays(ym)) / (o19 / d19)][, d := 100 * (copy - published)]
add("Single months since 2020, whole subway", "Not used",
  sprintf("%d of %d months within 1 point of the MTA's totals; they read %.1f points high in the last 12 months, because the 2019 file is missing riders", m[, sum(abs(d) <= 1)], nrow(m), m[ym >= first, mean(d)]))
rid <- r("station_riders")
m19 <- fread("ridership/reference/mta_2019_subway_tables.csv", sep = "|",
  colClasses = list(character = "station_complex_id"))
add("Riders missing from the 2019 hourly file", "Measured",
  sprintf("%s of the MTA's 2019 total, which is why times of day and single months read slightly high",
  pct(1 - rid[year == 2019, sum(riders)] / m19[, sum(annual_2019)], 2)))

# --- every station, in the years the MTA has published by station: its average for the year over its average for 2019 ---
# Times Sq and Bryant Pk share a row
m25 <- fread("ridership/reference/mta_2025_subway_tables.csv", sep = "|",
  colClasses = list(character = "station_complex_ids"))
one <- m25[!grepl("[^0-9]", station_complex_ids)]
pub <- rbind(melt(one, id.vars = "station_complex_ids", measure.vars = paste0("avg_weekday_", 2020:2025),
  variable.factor = FALSE)[, .(id = station_complex_ids, year = as.integer(sub("avg_weekday_", "", variable)),
  day_type = "weekday", v = as.numeric(value))],
             one[, .(id = station_complex_ids, year = 2025L, day_type = "weekend", v = as.numeric(avg_weekend_2025) /
               2)], one[, .(id = station_complex_ids, year = 2025L, day_type = "all_days", v = as.numeric(annual_2025) /
               365)])
b19 <- rbind(m19[, .(id = station_complex_id, day_type = "weekday", b = avg_weekday_2019)],
  m19[, .(id = station_complex_id, day_type = "weekend", b = avg_weekend_2019 / 2)],
  m19[, .(id = station_complex_id, day_type = "all_days", b = annual_2019 / 365)])
s <- merge(r("station_year")[time_of_day == "all_day" & year < now, .(id = station_complex_id, day_type, year,
  copy = recovery)], merge(pub, b19, by = c("id", "day_type"))[, .(id, day_type, year, published = v / b)],
  by = c("id", "day_type", "year"))[!is.na(copy) & !is.na(published)]
s <- merge(s, q("SELECT station_complex_id AS id, station_complex AS name FROM station_complex"), by = "id")[,
  d := 100 * (copy - published)]
far <- function(z) { w <- z[which.max(abs(d))]
  sprintf("the furthest is %s, %s here and %s from the MTA", w$name, pct(w$copy), pct(w$published)) }
for (k in names(DAYS)) add(sprintf("2025 at every station, %s", DAYS[[k]]), "Not used",
  s[year == 2025 & day_type == k, sprintf("%d of %d stations within 1 point of the MTA's, %d within half a point; %s",
  sum(abs(d) <= 1), .N, sum(abs(d) <= .5), far(.SD))])
for (y in 2020:2024) add(sprintf("%d at every station, weekdays", y), "Not used",
  s[year == y & day_type == "weekday", sprintf("%d of %d stations within 1 point of the MTA's; %s", sum(abs(d) <= 1),
  .N, far(.SD))])

# --- the same numbers worked out by other code: counts_only.R, straight from the raw station-days ---
co <- fread("ridership/notes/method_checks/counts_only.csv", colClasses = list(character = "station_complex_id"))
st <- r("station_year")[year == now]; VIEW <- c("weekday", "weekend", "all_days")
mine <- st[(time_of_day == "all_day") | (day_type == "weekday" & time_of_day %in% c("rush", "am_peak", "pm_peak",
  "off_peak")), .(station_complex_id, view = fifelse(time_of_day == "all_day", day_type, time_of_day),
  copy = 100 * recovery)][!is.na(copy)]
z <- merge(mine, co[, .(station_complex_id, view, percent)], by = c("station_complex_id", "view"), all = TRUE)
add("Every station and view, worked out again from the raw counts", "Second calculation",
  sprintf("%s of %s figures the same to a tenth of a point", n(z[, sum(abs(copy - percent) <= .0501, na.rm = TRUE)]),
  n(nrow(z))))
nt <- r("nta_year")[time_of_day == "all_day" & day_type == "all_days" & year == now]
stn <- st[time_of_day == "all_day" & day_type == "all_days"]
add("Neighborhoods add up to their stations", "Second calculation",
  sprintf("%s and %s riders a day", n(round(sum(nt$avg_daily_entries, na.rm = TRUE))),
  n(round(sum(stn$avg_daily_entries)))))
C <- rbindlist(L)
fwrite(C, "ridership/notes/method_checks/recovery_vs_mta.csv")
options(datatable.prettyprint.char = 200); print(C, nrows = 40)
duckdb_register(mem, "out_tbl", as.data.frame(C))
f <- file.path(FINAL, "recovery_vs_mta.parquet")
unlink(f); invisible(dbExecute(mem, sprintf("COPY out_tbl TO '%s' (FORMAT parquet)", f)))
