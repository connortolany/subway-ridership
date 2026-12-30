# 10_recovery.R: every recovery number the map shows. Each is one count over another; nothing is
# split, spread, scaled or filled in.
# Days (all days, weekdays, weekends): riders on an average day in the last 12 months, in the MTA's hourly file,
# over the average the MTA published for the station for 2019.
# Times of day: the hourly file in both years, the last 12 months over all of 2019, because the MTA publishes no
# 2019 averages by hour.
# Single months: the hourly file in both years, a month over the same month of 2019, for the same reason.
# Every rider and every day counts, the way the MTA counts them, so a day a station was closed is a day with no
# riders. Weekdays and weekends leave out the MTA's seven holidays. The 2019 hourly file is missing about 1% of the
# riders in the MTA's 2019 total, so times of day and single months read slightly high.
# Howard Beach is missing about a third (AirTrain riders), so it has a figure for days and none for times of day or
# single months.
#
# Reads the database, the MTA's 2019 station table, and the station notes and lists of 2019 closures
# (ridership/reference/).
# Writes ridership/data/final/: station_, nta_ and system_ month and year tables, the summaries, station_baseline,
# station_riders, station_days_shut and station_mark (the notes on stations that work disrupted in 2019). In the
# year tables the latest year is the last 12 months, and earlier years are calendar years.
# It then loads the same tables into the database, so later steps read the same numbers. Run from the repository's
# top folder: Rscript ridership/scripts/10_recovery.R
suppressPackageStartupMessages({library(data.table); library(duckdb)}); setDTthreads(4)
FINAL <- "ridership/data/final"; dir.create(FINAL, recursive = TRUE, showWarnings = FALSE)
con <- dbConnect(duckdb(shared_home = FALSE), "ridership/data/ridership.duckdb", read_only = TRUE)
q <- function(x) as.data.table(dbGetQuery(con, x))
mem <- dbConnect(duckdb(shared_home = FALSE))
pq <- function(f) as.data.table(dbGetQuery(mem, sprintf("SELECT * FROM read_parquet('%s')", f)))
SAVED <- character(0)
save_as <- function(d, name) { SAVED <<- c(SAVED, name)
  duckdb_register(mem, "out_tbl", as.data.frame(d))
  f <- file.path(FINAL, paste0(name, ".parquet"))
  unlink(f); dbExecute(mem, sprintf("COPY out_tbl TO '%s' (FORMAT parquet)", f)); duckdb_unregister(mem, "out_tbl") }
span <- q("SELECT latest_complete_month AS last FROM data_span")$last; source("ridership/scripts/mta_holidays.R")
# the MTA's published 2019, every station
m19 <- fread("ridership/reference/mta_2019_subway_tables.csv", sep = "|",
  colClasses = list(character = "station_complex_id"))
# the MTA's weekend is a Saturday plus a Sunday
PUB <- rbind(m19[, .(id = station_complex_id, day_type = "weekday", base = avg_weekday_2019)],
  m19[, .(id = station_complex_id, day_type = "weekend", base = avg_weekend_2019 / 2)],
             m19[, .(id = station_complex_id, day_type = "all_days", base = annual_2019 / 365)])
stopifnot(!anyNA(PUB$base), all(PUB$base > 0))
NO_HOURS <- "198"      # Howard Beach: AirTrain riders, about a third of its 2019, aren't in the hourly file

# --- riders by station, day and time of day, as the MTA counted them ------------------------------
P <- q(sprintf("
  SELECT s.station_complex_id AS id, s.day, s.ym, s.year::INT AS year, s.month::INT AS month,
         c.isodow::INT AS dow, s.entries::DOUBLE AS all_day, s.status,
         coalesce(p.am_peak, 0)::DOUBLE AS am_peak, coalesce(p.midday, 0)::DOUBLE AS midday,
         coalesce(p.pm_peak, 0)::DOUBLE AS pm_peak, coalesce(p.evening, 0)::DOUBLE AS evening,
         coalesce(p.overnight, 0)::DOUBLE AS overnight
  FROM station_day_status s
  JOIN calendar c USING (day)
  LEFT JOIN (
    PIVOT (SELECT station_complex_id, day, period, entries
           FROM station_day_period WHERE transit_mode = 'subway')
    ON period IN ('am_peak', 'midday', 'pm_peak', 'evening', 'overnight')
    USING sum(entries)) p USING (station_complex_id, day)
  WHERE s.transit_mode = 'subway' AND s.day >= DATE '2019-01-01' AND s.ym <= '%s'", span))
P[, major := mta_holiday(day)]
P[, kind := fifelse(major, "hol", fifelse(dow <= 5, "wd", fifelse(dow == 6, "sat", "sun")))]
P[, `:=`(rush = am_peak + pm_peak, off_peak = midday + evening + overnight)]
TOD <- c("all_day", "rush", "am_peak", "midday", "pm_peak", "evening", "overnight", "off_peak")
stopifnot(P[, max(abs(all_day - rush - off_peak))] < 0.5)      # the times of day add up to the day
P[, open := !startsWith(status, "closed") & all_day > 0]

# every rider, closed days included, to check against the MTA's yearly totals
save_as(P[, .(riders = sum(all_day)), by = .(station_complex_id = id, year)], "station_riders")

# --- averages by month: weekdays, Saturdays, Sundays, holidays ------------------------------------
cal <- unique(P[, .(day, ym, kind)])[, .(n = .N), by = .(ym, kind)]
months <- function(sums) {      # sums: id, ym, kind, days counted, total by time of day
  m <- melt(sums, id.vars = c("id", "ym", "kind", "days"), variable.name = "tod", value.name = "s",
    variable.factor = FALSE)[, a := fifelse(days > 0, s / days, NA_real_)]
  w <- dcast(m, id + tod + ym ~ kind, value.var = c("a", "days"), fill = NA)
  n <- dcast(cal, ym ~ kind, value.var = "n", fill = 0)
  setnames(n, c("wd", "sat", "sun", "hol"), c("n_wd", "n_sat", "n_sun", "n_hol")); w <- merge(w, n, by = "ym")
  for (x in c("days_wd", "days_sat", "days_sun", "days_hol")) set(w, which(is.na(w[[x]])), x, 0)
  w[, `:=`(year = as.integer(substr(ym, 1, 4)), month = as.integer(substr(ym, 6, 7)), n_all = n_wd + n_sat + n_sun +
    n_hol)]
  w[, a_all := (a_wd * n_wd + a_sat * n_sat + a_sun * n_sun + fifelse(n_hol > 0, a_hol * n_hol, 0)) / n_all][]
}
# every day counts, closed or not
S <- months(P[, c(list(days = .N), lapply(.SD, sum)), by = .(id, ym, kind), .SDcols = TOD])
sysday <- P[id != NO_HOURS, lapply(.SD, sum), by = .(day, ym, kind), .SDcols = TOD]
Y <- months(sysday[, c(list(id = "subway", days = .N), lapply(.SD, sum)), by = .(ym, kind), .SDcols = TOD])
long <- function(w) rbindlist(lapply(c("weekday", "weekend", "all_days"),
  function(d) w[, .(id, tod, ym, year, month, day_type = d,
  avg = switch(d, weekday = a_wd, weekend = (a_sat + a_sun) / 2, all_days = a_all),
  days_in_month = switch(d, weekday = n_wd, weekend = n_sat + n_sun, all_days = n_all))]))
SL <- long(S); YL <- long(Y)
# How many days each station was open, to show beside its number. It changes no number.
opened <- rbind(P[kind == "wd", .(day_type = "weekday", days_open = sum(open)), by = .(id, ym)],
  P[kind %in% c("sat", "sun"), .(day_type = "weekend", days_open = sum(open)), by = .(id, ym)],
  P[, .(day_type = "all_days", days_open = sum(open)), by = .(id, ym)])
SL <- merge(SL, opened, by = c("id", "ym", "day_type")); stopifnot(!anyNA(SL$avg))

# --- single months: a month over the same month of 2019, both from the hourly file ----------------
SL[id == NO_HOURS & year == 2019, avg := NA_real_]
base <- SL[year == 2019, .(id, tod, month, day_type, avg, days_open, days_in_month)]
SL <- merge(SL[year >= 2020],
  base[, .(id, tod, month, day_type, base = avg, open19 = days_open, days19 = days_in_month)],
  by = c("id", "tod", "month", "day_type"))
YL <- merge(YL[year >= 2020], YL[year == 2019, .(tod, month, day_type, base = avg)], by = c("tod", "month", "day_type"))
SL[, recovery := avg / fifelse(base > 0, base, NA_real_)]; YL[, recovery := avg / base]
SL[YL, on = c("tod", "ym", "day_type"), sys := i.recovery][, gap := 100 * (recovery - sys)]
# the month-by-month graph skips a month the station was mostly shut in 2019; the year's number still counts it
SL[, not_drawn := is.na(recovery) | open19 < 0.5 * days19]

# --- the last 12 months, and each calendar year from 2020 -----------------------------------------
all_m <- sort(unique(YL$ym)); l12 <- tail(all_m, 12); this_year <- substr(span, 1, 4)
SPANS <- c(lapply(setNames(nm = as.character(2020:(as.integer(this_year) - 1))),
  function(y) grep(paste0("^", y), all_m, value = TRUE)), setNames(list(l12), this_year))
stopifnot(lengths(SPANS) == 12)
# riders on an average weekday, weekend day and day over these months, for every station and time of day
span_avg <- function(ms) {
  # every station has a row for every day
  d <- P[ym %in% ms]
  n <- unique(d[, .(day, kind)])[, .N, by = kind]; stopifnot(d[, uniqueN(day), by = id][, all(V1 == sum(n$N))])
  x <- melt(d[, lapply(.SD, sum), by = .(id, kind), .SDcols = TOD], id.vars = c("id", "kind"), variable.name = "tod",
    value.name = "s", variable.factor = FALSE)[n, on = "kind", n := i.N]
  x[, .(weekday = sum(s[kind == "wd"]) / n[kind == "wd"],
    weekend = (sum(s[kind == "sat"]) / n[kind == "sat"] + sum(s[kind == "sun"]) / n[kind == "sun"]) / 2,
    all_days = sum(s) / sum(n)), by = .(id, tod)] |>
    melt(id.vars = c("id", "tod"), variable.name = "day_type", value.name = "now", variable.factor = FALSE)
}
ss <- rbindlist(lapply(SPANS, span_avg), idcol = "group")
# times of day: the hourly file's 2019
hours19 <- span_avg(sprintf("2019-%02d", 1:12))[tod != "all_day" & id != NO_HOURS, .(id, tod, day_type, base = now)]
# days: the MTA's published 2019
ss <- merge(ss, rbind(hours19, PUB[, .(id, tod = "all_day", day_type, base)]), by = c("id", "tod", "day_type"),
  all.x = TRUE)
stopifnot(ss[is.na(base), all(id == NO_HOURS & tod != "all_day")])
ss[, recovery := now / fifelse(base > 0, base, NA_real_)][, months := 12L]
# the whole subway is its stations added up
sy <- ss[!is.na(base), .(now = sum(now), base = sum(base), months = 12L), by = .(tod, day_type, group)][,
  recovery := now / base]

# --- the tables the app reads, in the app's own column names --------------------------------------
st <- q("SELECT station_complex_id AS id, station_complex, borough, nta_code, nta_name FROM station_complex WHERE transit_mode = 'subway'")
save_as(YL[, .(time_of_day = tod, ym, year, month, day_type, avg_daily_entries = avg, avg_daily_entries_2019 = base,
  recovery)][order(time_of_day, ym, day_type)], "system_month")
save_as(sy[, .(time_of_day = tod, day_type, year = as.integer(group), months, first_month = SPANS[[group]][1],
  last_month = SPANS[[group]][12], avg_daily_entries = now, avg_daily_entries_2019 = base, recovery,
  from_2019 = fifelse(tod == "all_day", "the MTA's published averages", "the hourly file")), by = group][,
  !"group"][order(time_of_day, day_type, year)], "system_year")
save_as(SL[, .(station_complex_id = id, time_of_day = tod, ym, year, month, day_type, days_in_month, days_open,
  avg_daily_entries = avg, baseline_avg_daily_entries = base, recovery, system_recovery = sys, gap_pp = gap,
  low_coverage = not_drawn, partial_month = days_open < days_in_month)][order(station_complex_id, time_of_day, ym,
  day_type)], "station_month")
ss[sy, on = c("tod", "day_type", "group"), sys := i.recovery]
save_as(ss[, .(station_complex_id = id, time_of_day = tod, day_type, year = as.integer(group), months,
  avg_daily_entries = now, avg_daily_entries_2019 = base, recovery, system_recovery = sys,
  gap_pp = 100 * (recovery - sys))][order(station_complex_id, time_of_day, day_type, year)], "station_year")
save_as(base[, .(station_complex_id = id, time_of_day = tod, month, day_type, avg_2019 = avg,
  days_open_2019 = days_open, days_2019 = days_in_month, baseline = avg, baseline_source = "2019",
  baseline_replaced_because = NA_character_)][order(station_complex_id, time_of_day, month, day_type)],
  "station_baseline")
beh <- SL[ym >= "2020-04" & not_drawn == FALSE, .(months_observed = .N, months_behind = sum(gap < 0)),
  by = .(id, tod, day_type)]
# the last 12 months
grid <- CJ(id = st$id, tod = TOD, day_type = c("weekday", "weekend", "all_days"))
sm <- merge(grid, st, by = "id"); y0 <- ss[group == this_year]
sm <- merge(sm, y0[, .(id, tod, day_type, avg_daily_entries_latest_12m = now, avg_daily_entries_2019 = base,
  recovery_latest_12m = recovery, months_in_latest_12m = months)], by = c("id", "tod", "day_type"), all.x = TRUE)
sm <- merge(sm, beh, by = c("id", "tod", "day_type"), all.x = TRUE)
sm[sy[group == this_year], on = c("tod", "day_type"), system_recovery_latest_12m := i.recovery]
shut_long <- q("SELECT station_complex_id AS id, count(*) AS long_closures, string_agg(first_closed_day || ' to ' || last_closed_day, '; ' ORDER BY first_closed_day) AS long_closure_dates
                FROM closure_run WHERE long_closure AND transit_mode = 'subway' GROUP BY ALL")
sm <- merge(sm, shut_long, by = "id", all.x = TRUE); sm[is.na(long_closures), long_closures := 0]
# A light 2019, by the MTA's yearly totals: the station's 2019 over its 2018, over the same for the whole subway.
# Shown on the Data checks tab, and used in nothing.
sm <- merge(sm, m19[, .(id = station_complex_id, mta_2019_vs_2018 = (annual_2019 / annual_2018) /
  (sum(annual_2019) / sum(annual_2018)))], by = "id", all.x = TRUE)
sm[, gap_latest_12m_pp := 100 * (recovery_latest_12m - system_recovery_latest_12m)]
setnames(sm, c("id", "tod"), c("station_complex_id", "time_of_day")); save_as(sm, "station_summary")
# A neighborhood is its stations added up.
nta <- q("SELECT n.nta_code, n.nta_name, n.borough, n.nta_type, count(*) AS stations, string_agg(c.station_complex, '; ' ORDER BY c.station_complex) AS station_names
          FROM nta n JOIN station_complex c USING (nta_code) WHERE c.transit_mode = 'subway' GROUP BY ALL ORDER BY n.nta_code")
nm <- merge(SL, st[, .(id, nta_code)], by = "id")[, used := !is.na(base)]
nm <- nm[, .(stations_in_nta = .N, stations_used = sum(used), avg_daily_entries = if (any(used)) sum(avg[used]) else
  NA_real_, baseline_avg_daily_entries = if (any(used)) sum(base[used]) else NA_real_, system_recovery = sys[1]),
  by = .(nta_code, time_of_day = tod, ym, year, month, day_type)]
nm[, `:=`(recovery = avg_daily_entries / fifelse(baseline_avg_daily_entries > 0, baseline_avg_daily_entries, NA_real_),
  low_coverage = stations_used == 0 | !(baseline_avg_daily_entries > 0),
  some_stations_left_out = stations_used < stations_in_nta)][, gap_pp := 100 * (recovery - system_recovery)]
save_as(merge(nta[, .(nta_code, nta_name, borough, nta_type)], nm, by = "nta_code")[order(nta_code, time_of_day, ym,
  day_type)], "nta_month")
ny <- merge(ss, st[, .(id, nta_code)], by = "id")[, used := !is.na(recovery)][,
  .(months = max(months), avg_daily_entries = if (any(used)) sum(now[used]) else NA_real_,
  avg_daily_entries_2019 = if (any(used)) sum(base[used]) else NA_real_, system_recovery = sys[1]),
  by = .(nta_code, time_of_day = tod, day_type, year = as.integer(group))]
ny[, recovery := avg_daily_entries / avg_daily_entries_2019][, gap_pp := 100 * (recovery - system_recovery)]
save_as(merge(nta[, .(nta_code, nta_name, borough)], ny, by = "nta_code")[order(nta_code, time_of_day, day_type, year)],
  "nta_year")
ns <- CJ(nta_code = nta$nta_code, time_of_day = TOD, day_type = c("weekday", "weekend", "all_days"))
ns <- merge(nta, ns, by = "nta_code")
ns <- merge(ns, ny[year == as.integer(this_year),
  .(nta_code, time_of_day, day_type, avg_daily_entries_latest_12m = avg_daily_entries, avg_daily_entries_2019,
  recovery_latest_12m = recovery, months_in_latest_12m = months)], by = c("nta_code", "time_of_day", "day_type"),
  all.x = TRUE)
ns <- merge(ns, nm[ym >= "2020-04" & low_coverage == FALSE, .(months_observed = .N, months_behind = sum(gap_pp < 0)),
  by = .(nta_code, time_of_day, day_type)], by = c("nta_code", "time_of_day", "day_type"), all.x = TRUE)
ns[sy[group == this_year], on = c(time_of_day = "tod", "day_type"), system_recovery_latest_12m := i.recovery][,
  gap_latest_12m_pp := 100 * (recovery_latest_12m - system_recovery_latest_12m)]
save_as(ns[order(nta_code, time_of_day, day_type)], "nta_summary")
# --- stations where work disrupted 2019: a note on the card and a dashed ring. Their numbers aren't touched. ----
from19 <- as.IDate("2019-01-01"); to19 <- as.IDate("2019-12-31")
# The notes, their dates and where each comes from: ridership/reference/station_notes_2019.csv. A note shows when
# the work covers two weeks of 2019.
notes19 <- fread("ridership/reference/station_notes_2019.csv", sep = "|", quote = "", colClasses = "character")
stopifnot(all(notes19$station_complex_id %in% st$id))
in_2019 <- function(from, to) pmin(as.IDate(to), to19) - pmax(as.IDate(from), from19) >= 14
notes19 <- notes19[in_2019(from, to)]
# Every platform the MTA's closure list, or the list of what it leaves out, has closed for two weeks of 2019 must
# have a note.
closed <- rbind(fread("ridership/reference/mta_station_closures_2014_2019.csv", sep = "|", colClasses = "character"),
  fread("ridership/reference/station_closures_2019_more.csv", sep = "|", colClasses = "character"),
  fill = TRUE)[station_complex_id %in% st$id & closed != ""]
closed <- closed[in_2019(closed, fifelse(is.na(opened) | opened == "", "2020-02-29", opened))]
unnoted <- closed[!station_complex_id %in% notes19[grepl("closed", what) & !grepl("next stop", what),
  station_complex_id], unique(station)]
if (length(unnoted)) stop("Closed in 2019, with no note in station_notes_2019.csv: ", paste(unnoted, collapse = "; "))
mark <- notes19[, .(mark = "disrupted 2019", weekend_only = all(what == "L weekends"),
  short = paste(what, collapse = "; "), note = paste(note, collapse = " ")), by = station_complex_id]
# Stations closed on more than a quarter of the weekend days of 2019, for ordinary weekend work.
we19 <- P[year == 2019 & kind %in% c("sat", "sun"), .(shut = sum(!open), days = .N), by = .(station_complex_id = id)][
  shut > days / 4 & !station_complex_id %in% mark$station_complex_id]
mark <- rbind(mark, we19[, .(station_complex_id, mark = "disrupted 2019", weekend_only = TRUE,
  short = "often closed on weekends", note = sprintf("This station was closed on %d of %d weekend days in 2019.", shut,
  days))])
mark <- rbind(mark, data.table(station_complex_id = "198", mark = "airtrain", weekend_only = FALSE,
  short = "no time of day", note = "Its 2019 includes AirTrain riders the hourly file misses. Nobody publishes when they rode, so it has no time of day and no single months."), use.names = TRUE)
# Days closed in 2019 and in the last 12 months, for the card.
C2 <- rbind(P[year == 2019, .(id, year, kind, open)], P[ym %in% l12, .(id, year = as.integer(this_year), kind, open)])
dshut <- rbindlist(lapply(list(all_days = c("wd", "sat", "sun", "hol"), weekday = "wd", weekend = c("sat", "sun")),
  function(k) C2[kind %in% k, .(shut = sum(!open), days = .N), by = .(id, year)]), idcol = "day_type")
save_as(dshut[, .(station_complex_id = id, year, day_type, shut, days)], "station_days_shut")
sa <- merge(mark, st[, .(station_complex_id = id, station = station_complex)], by = "station_complex_id")
for (d in c("all_days", "weekday", "weekend")) { v <- ss[tod == "all_day" & day_type == d & group == this_year,
  .(station_complex_id = id, now = round(now), then = round(base), recovery = round(100 * recovery))]
  setnames(v, 2:4, paste(d, c("riders a day now", "riders a day 2019", "percent of 2019")))
  sa <- merge(sa, v, by = "station_complex_id") }
fwrite(sa[order(-`all_days percent of 2019`)][, !c("mark", "weekend_only", "station_complex_id")],
  "ridership/notes/method_checks/stations_disrupted_2019.csv")
# What the station table's "Disrupted in 2019" column says: what happened, and on how many of the view's days. A
# closed station's days are counted from its riders, as on its card, and "Next stop closed" is that station's own
# count. The rest are counted from the note's dates: the first day through the day before things were back to
# normal ("to"), without the breaks in the file, when the work was paused.
SAYS <- c(closed = "Closed", `half closed` = "Half closed", `the next stop was closed` = "Next stop closed",
  `its 1 train platforms were closed` = "1 train platforms closed",
          `trains skipped the next stop` = "Trains skipped next stop",
            `trains skipped a nearby stop` = "Trains skipped nearby stop", `L weekends` = "L trains cut",
            `bus riders` = "Bus riders not counted")
stopifnot(all(notes19$what %in% names(SAYS)))
days19 <- unique(P[year == 2019, .(day = as.IDate(day), kind)])
KINDS <- list(all_days = unique(days19$kind), weekday = "wd", weekend = c("sat", "sun"))
UNIT <- c(all_days = "day", weekday = "weekday", weekend = "weekend day")
span_days <- function(from, to, breaks, kinds) {
  d <- days19[kind %in% kinds & day >= as.IDate(from) & day < as.IDate(to), day]
  for (b in strsplit(breaks, "; ", fixed = TRUE)[[1]]) { e <- as.IDate(strsplit(b, " to ", fixed = TRUE)[[1]])
    d <- d[d < e[1] | d > e[2]] }
  length(d)
}
shut19 <- function(ids, dt) { x <- dshut[year == 2019 & day_type == dt]; x$shut[match(ids, x$id)] }
for (dt in names(KINDS)) {
  z <- copy(notes19)[, n := mapply(function(what, from, to, breaks) span_days(from, to, breaks,
    if (what == "L weekends") intersect(KINDS$weekend, KINDS[[dt]]) else KINDS[[dt]]), what, from, to, breaks)]
  z[what == "closed", n := shut19(station_complex_id, dt)]
  z[what == "the next stop was closed", n := { near <- z[what == "closed"][.SD, on = c("from", "to"), x.n]
    fcoalesce(as.integer(near), as.integer(n)) }]
  unit <- z[, fifelse(what == "L weekends", UNIT[["weekend"]], UNIT[[dt]])]
  z[, says := sprintf("%s %d %s%s", SAYS[what], n, unit, fifelse(n == 1, "", "s"))][n == 0, says := NA_character_]
  z <- z[!is.na(says), .(says = { t <- paste(says, collapse = "; ")
    if (.N > 1) gsub("; T", "; t", t, fixed = TRUE) else t }), by = station_complex_id]
  often <- mark[short == "often closed on weekends", station_complex_id]
  n <- shut19(often, dt)
  z <- rbind(z, data.table(station_complex_id = often, says = fifelse(n > 0, sprintf("Closed %d %ss", n, UNIT[[dt]]),
    NA_character_)))
  mark[z, on = "station_complex_id", (paste0("days_", dt)) := i.says]
}
stopifnot(mark[mark == "disrupted 2019", !anyNA(days_all_days) & !anyNA(days_weekend)],
  mark[mark == "disrupted 2019" & !weekend_only, !anyNA(days_weekday)])
save_as(mark, "station_mark")

cat("Last 12 months:", l12[1], "to", l12[12], "\n")
print(dcast(sy[group == this_year], tod ~ day_type, value.var = "recovery")[,
  lapply(.SD, function(x) if (is.numeric(x)) round(100 * x, 2) else x)])
print(mark[, .N, by = short][order(-N)])
stopifnot(ss[tod == "all_day" & group == this_year, !anyNA(recovery)], uniqueN(ss$id) == nrow(st))
# The database holds the same tables, so nothing downstream can read other numbers.
dbDisconnect(con, shutdown = TRUE); con <- dbConnect(duckdb(shared_home = FALSE), "ridership/data/ridership.duckdb")
for (t in SAVED) invisible(dbExecute(con,
  sprintf("CREATE OR REPLACE TABLE main.%s AS SELECT * FROM read_parquet('%s/%s.parquet')", t, FINAL, t)))
dbDisconnect(con, shutdown = TRUE)
