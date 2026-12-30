# counts_only.R: the map's numbers worked out a second time, by separate code, straight from the raw station-days.
# Days: riders on an average day in the last 12 months, over the average the MTA published for the station for all
# of 2019.
# Hours: the MTA's hourly file in both years, last 12 months over 2019, exactly as it counted them.
# It first tries the same thing on 2025, where the MTA has published every station, so the answer can be checked.
# Run from the repository's top folder: Rscript ridership/scripts/checks/counts_only.R. Writes
# ridership/notes/method_checks/counts_only*.csv.
suppressPackageStartupMessages({library(duckdb); library(data.table)}); options(width = 200)
con <- dbConnect(duckdb(shared_home = FALSE), "ridership/data/ridership.duckdb", read_only = TRUE)
q <- function(x) as.data.table(dbGetQuery(con, x))
source("ridership/scripts/mta_holidays.R")
m19 <- fread("ridership/reference/mta_2019_subway_tables.csv", sep = "|",
  colClasses = list(character = "station_complex_id"))
m25 <- fread("ridership/reference/mta_2025_subway_tables.csv", sep = "|",
  colClasses = list(character = "station_complex_ids"))
last <- q("SELECT latest_complete_month AS m FROM data_span")$m
ends <- as.Date(paste0(last, "-01")); first <- format(seq(ends, by = "-11 months", length.out = 2)[2], "%Y-%m")
kind <- function(d) { d[, day := as.Date(day)][, dow := isoweekday(day)][, kind := fifelse(mta_holiday(day), "hol",
  fifelse(dow <= 5, "wd", fifelse(dow == 6, "sat", "sun")))][] }
isoweekday <- function(d) as.integer(format(d, "%u"))
S <- kind(q("SELECT station_complex_id AS id, day, ym, entries::DOUBLE AS e FROM station_day_status WHERE transit_mode = 'subway' AND (ym LIKE '2019%' OR ym >= '2025-01')"))
avgs <- function(d) { n <- unique(d[, .(day, kind)])[, .N, by = kind]
  a <- d[, .(s = sum(e)), by = .(id, kind)][n, on = "kind", a := s / i.N]
  w <- dcast(a, id ~ kind, value.var = "a", fill = 0)
  merge(w[, .(id, weekday = wd, weekend = (sat + sun) / 2)], d[, .(all_days = sum(e) / uniqueN(d$day)), by = id],
    by = "id") }
now <- avgs(S[ym >= first & ym <= last]); y25 <- avgs(S[ym %like% "^2025"]); file19 <- avgs(S[ym %like% "^2019"])
off19 <- m19[, .(id = station_complex_id, weekday19 = avg_weekday_2019, weekend19 = avg_weekend_2019 / 2,
  all19 = annual_2019 / 365)]
cat("Last 12 months:", first, "to", last, "\n\n")
# --- 1. try it on 2025, which the MTA has published ---
p25 <- m25[!grepl("[^0-9]", station_complex_ids), .(id = station_complex_ids, wd25 = as.numeric(avg_weekday_2025),
  we25 = as.numeric(avg_weekend_2025) / 2)]
t <- merge(merge(y25, p25, by = "id"), off19, by = "id")[weekday19 > 0]
t[, `:=`(d_wd = 100 * (weekday - wd25) / weekday19, d_we = 100 * (weekend - we25) / weekend19)]
for (v in c("d_wd", "d_we")) cat(sprintf("2025 %s: %d stations | within half a point %d | within 1 point %d | within 2 %d | middle %.2f | furthest %.1f\n", v, nrow(t[is.finite(get(v))]), t[abs(get(v)) <= .5, .N], t[abs(get(v)) <= 1, .N], t[abs(get(v)) <= 2, .N], t[is.finite(get(v)), median(get(v))], t[is.finite(get(v)), max(abs(get(v)))]))
print(t[abs(d_wd) > 1 | abs(d_we) > 2, .(id, d_wd = round(d_wd, 1), d_we = round(d_we, 1))][order(-abs(d_wd))][1:12])
# --- 2. the whole subway against the MTA's own monthly totals ---
o <- q("SELECT ym, official_monthly_subway AS off FROM validation_official_monthly")
a <- o[ym >= first & ym <= last, sum(off)]; b <- o[ym %like% "^2019", sum(off)]
cat(sprintf("\nWhole subway, last 12 months over 2019: MTA's totals %.2f%% | this %.2f%% | riders %s against %s\n",
  100 * (a / uniqueN(S[ym >= first & ym <= last, day])) / (b / 365), 100 * now[, sum(all_days)] / off19[, sum(all19)],
  format(S[ym >= first & ym <= last, sum(e)], big.mark = ","), format(a, big.mark = ",")))
# --- 3. hours: the hourly file in both years ---
H <- kind(q(sprintf("SELECT station_complex_id AS id, day, period, entries::DOUBLE AS e FROM station_day_period WHERE transit_mode = 'subway' AND (year(day) = 2019 OR (strftime(day, '%%Y-%%m') BETWEEN '%s' AND '%s'))", first, last)))[kind == "wd"]
H[, y := fifelse(year(day) == 2019, "base", "now")]
nd <- S[kind == "wd" & (ym %like% "^2019" | (ym >= first & ym <= last)), .(n = uniqueN(day)),
  by = .(y = fifelse(ym %like% "^2019", "base", "now"))]
P <- list(rush = c("am_peak", "pm_peak"), am_peak = "am_peak", pm_peak = "pm_peak",
  off_peak = c("midday", "evening", "overnight"))
hr <- rbindlist(lapply(names(P), function(k) dcast(H[period %in% P[[k]], .(s = sum(e)), by = .(id, y)][nd, on = "y",
  s := s / i.n], id ~ y, value.var = "s", fill = 0)[, view := k]))
# --- 4. side by side with the map ---
fin <- dbConnect(duckdb(shared_home = FALSE))
sm <- setDT(dbGetQuery(fin,
  "SELECT station_complex_id AS id, station_complex AS station, nta_code, nta_name, borough, day_type, time_of_day, avg_daily_entries_latest_12m AS mnow, avg_daily_entries_2019 AS mbase FROM 'ridership/data/final/station_summary.parquet'"))
nm <- unique(sm[, .(id, station, nta_code, nta_name, borough)])
mp <- rbind(sm[time_of_day == "all_day", .(id, view = day_type, mnow, mbase)],
  sm[day_type == "weekday" & time_of_day %in% names(P), .(id, view = time_of_day, mnow, mbase)])
N <- merge(now, off19, by = "id")
new <- rbind(N[, .(id, view = "all_days", now = all_days, base = all19)],
  N[, .(id, view = "weekday", now = weekday, base = weekday19)],
  N[, .(id, view = "weekend", now = weekend, base = weekend19)], hr[id != "198", .(id, view, now, base)])
X <- merge(merge(new, mp, by = c("id", "view")), nm, by = "id")
X[, `:=`(new = 100 * now / base, map = 100 * mnow / mbase)]
cat("\n")
print(X[is.finite(new) & is.finite(map), .(this = round(100 * sum(now) / sum(base), 1),
  map = round(100 * sum(mnow) / sum(mbase), 1), stations = .N, within1 = sum(abs(new - map) <= 1),
  within3 = sum(abs(new - map) <= 3), middle = round(median(new - map), 2), furthest = round(max(abs(new - map)), 1)),
  by = view])
print(X[view == "all_days"][order(-abs(new - map))][1:12, .(station, new = round(new), map = round(map))])
fwrite(X[order(view, id), .(station_complex_id = id, station, nta_code, nta_name, borough, view,
  riders_now = round(now), riders_2019 = round(base), percent = round(new, 1), map_percent = round(map, 1))],
  "ridership/notes/method_checks/counts_only.csv")
fwrite(t[, .(station_complex_id = id, points_off_weekday_2025 = round(d_wd, 2),
  points_off_weekend_2025 = round(d_we, 2))], "ridership/notes/method_checks/counts_only_2025.csv")
