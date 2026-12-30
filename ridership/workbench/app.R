# ridership/workbench/app.R
# The subway ridership recovery map: a Shiny app, on one page.
# A filter bar picks the days (all days, weekdays, weekends, or weekends against weekdays) and, under weekdays, the
# time of day (rush hours, or rush hours against off-peak). The map shades neighborhoods; clicking one zooms in to its
# stations and lights the subway lines serving them, and the side card shows the place's months. Stations carry route
# bullets in their line colors. Below the map, every station or neighborhood is in a table.
# The styles are in look.css. It reads the pipeline's final tables and changes nothing. Every view is in the URL,
# so a link opens it.
#
# Run from the repository's top folder: Rscript -e 'shiny::runApp("ridership/workbench", port = 4852)'

suppressPackageStartupMessages({
  library(shiny); library(bslib); library(plotly); library(reactable); library(leaflet); library(htmltools)
})
PUBLIC <- TRUE   # FALSE adds a ridership view and the earlier years
source(here::here("ridership", "workbench", "data.R"))

# ---- Colors --------------------------------------------------------------------------------------
# Text is one near-black, with one gray for captions; the charts take the MTA's own colors, as measured from
# its public reports.
# - MTA_CHART: the performance books' four chart colors, unchanged January 2023 to December 2026. Their
#   weekday blue and weekend green pair is the books' own.
# - NAVY_DEEP and MTA_CHART gold: the designed reports' blue-and-gold pairing, for two series that
#   belong together (AM and PM rush; rush hours and off-peak).
# The map's own colors, below, are not the MTA's.
INK <- "#1a1a1a"; INK2 <- "#5c5c5c"; GRID <- "#e4e4e4"; AXIS <- "#8c8c8c"; SURF <- "#ffffff"
MTA_CHART <- c(blue = "#4A6896", green = "#6A9551", gold = "#E7A13D", red = "#BC2D30")
NAVY_DEEP <- "#00285A"
SEQ <- c("#cce3fd", "#9dc8f7", "#6aabf1", "#338ced", "#2370cd", "#1757ac", "#0e3d7e")
# Second sequential ramp, for census and jobs measures, so they never read as ridership on the same map:
# the blue ramp's lightness steps at the categorical orange's hue (passes the same ramp checks as SEQ).
SEQ_ORANGE <- c("#fcd7c8", "#f3b296", "#e98a60", "#de5e13", "#be4500", "#9d3000", "#731f00")
# Map steps. Each starts at a clearly colored step (not near white) and keeps neighbors far apart in
# lightness: the blue ramp's steps 250-650 (or 250/400/550/700 for one side of a diverging scale), and
# orange and red built at the same lightness at the full saturation of the palette's orange and red
# (more contrast than matching the blue ramp's softer saturation). All pass the dataviz ramp checks.
# Recovery is colored around the whole subway's own recovery: red below it, and above it steps whose
# hue moves from teal to blue-violet (so the far ends are clearly different colors, and the map isn't
# all blue). Same lightness steps as the red side; each side passes the dataviz ramp checks except
# single hue, by design for the teal-to-violet side.
MAP_ORANGE5 <- c("#ff8a4b", "#ee6d29", "#cf5000", "#b33500", "#930e00")
MAP_RED4 <- c("#ff7570", "#ed4748", "#bf0a21", "#8d0000")
MAP_ABOVE4 <- c("#40c7bd", "#009dbf", "#006bb5", "#24338d")
MAP_DIV8 <- c(rev(MAP_RED4), MAP_ABOVE4)  # far below ... far above
# Census change since 2015-2019: rises in violet, falls in green (hues the recovery scale doesn't use),
# and gray where the change is within the two releases' margins of error. Each ramp passes the dataviz
# ramp checks; the two light ends are told apart under color-blindness (CVD Delta E 14.7).
CHANGE_RISE4 <- c("#c6a0ee", "#a173d9", "#7b47bd", "#55218f")
CHANGE_FALL4 <- c("#6cc07f", "#3fa860", "#17803f", "#0a5a2a")
CHANGE_DIV8 <- c(rev(CHANGE_FALL4), CHANGE_RISE4)
NOCHANGE_FILL <- "#d6d6d6"
STATUS_COL <- c("open" = MTA_CHART[["blue"]], "closed: residual entries" = MTA_CHART[["gold"]],
                "closed: no entries" = MTA_CHART[["red"]], "excluded: incomplete day" = INK2)
# ---- Look: Libre Franklin, from Google Fonts by a plain stylesheet link, with Helvetica behind it. The
# styles themselves are in look.css.
SANS <- "'Libre Franklin', 'Helvetica Neue', Arial, sans-serif"
FONT_LINK <- "https://fonts.googleapis.com/css2?family=Libre+Franklin:ital,wght@0,400;0,600;1,400&family=Public+Sans:wght@400;600&display=swap"
APP_CSS <- paste(readLines(here::here("ridership", "workbench", "look.css")), collapse = "\n")
FONT <- SANS
# Big tables: bold heads over a black rule, no band behind them.
TABLE_THEME <- reactableTheme(style = list(fontFamily = FONT, color = INK),
                              headerStyle = list(color = INK, fontWeight = 600, borderColor = INK),
                              borderColor = "transparent")

# ---- Formats -------------------------------------------------------------------------------------
fmt_n <- function(x) ifelse(is.na(x), "—", format(round(x), big.mark = ",", trim = TRUE))
fmt_pct <- function(x, d = 0) ifelse(is.na(x), "—", paste0(formatC(100 * x, format = "f", digits = d), "%"))
# On the public map, figures are worked from the rounded figures shown beside them, so a difference
# always matches the two numbers it sits between: shares to the whole percent fmt_pct prints, entries
# to the whole entry fmt_n prints. The fuller version keeps them exact.
as_shown_pct <- function(x) if (PUBLIC) as.numeric(ifelse(is.na(x), NA, formatC(100 * x, format = "f", digits = 0))) /
  100 else x
as_shown_n <- function(x) if (PUBLIC) round(x) else x
DIFF_DIGITS <- if (PUBLIC) 0 else 1   # the tables' difference columns
fmt_pp <- function(x, d = 1) ifelse(is.na(x), "—", paste0(ifelse(x > 0, "+", ""), formatC(x, format = "f", digits = d),
  " pts"))
# "7.9 pts below the whole subway": a station's recovery minus the whole subway's, in words.
fmt_vs <- function(x, d = 1) ifelse(is.na(x), "—", ifelse(round(x, d) == 0, "level with the whole subway",
  sprintf("%s pts %s the whole subway", formatC(abs(x), format = "f", digits = d), ifelse(x > 0, "above", "below"))))
VS_LABEL <- "Compared with the whole subway (points)"
month_label <- function(m) format(as.Date(paste0(m, "-01")), "%b %Y")
month_date <- function(m) if (length(m)) as.Date(paste0(m, "-01")) else as.Date(character(0))
DAY_LABEL <- c(weekday = "Weekdays", weekend = "Weekends", all_days = "All days")
DAY_WORD <- c(weekday = "weekday", weekend = "weekend day", all_days = "day")   # "Average weekday", "Average day"
# Route bullets from a station's daytime routes ("N W"), in the MTA's order and GTFS colors.
ROUTE_COL <- unique(station_routes[, .(short_name, color, text_color)], by = "short_name")
bullets_for <- function(routes) vapply(routes, function(s) {
  r <- ROUTE_COL[match(strsplit(s, " ")[[1]], short_name)]
  paste0('<span class="rb-row">', paste(sprintf('<span class="rb" style="background:%s;color:%s">%s</span>', r$color,
    r$text_color,
                                                 htmlEscape(r$short_name)), collapse = ""), "</span>")
}, "", USE.NAMES = FALSE)
# A station's name without the routes in brackets, which the bullets show: "Astoria-Ditmars Blvd (N,W)".
plain_name <- function(x) sub("\\s*\\([^()]*\\)$", "", x)
# Under each figure: the source, then notes.
fig_src <- function(source, note = NULL, more = NULL) div(class = "fig-src", span(class = "lbl", "Source: "), source,
  lapply(names(more), function(n) div(class = "more", span(class = "lbl", paste0(n, ": ")), more[[n]])),
  if (!is.null(note)) tagList(if (is.null(more)) tags$br(), span(class = "lbl", "Note: "), note))
SUBWAY_GRAY <- "#5a5a5a"
# The side card's charts: the picked place in one color, the whole subway in gray; the comparison
# measures' halves keep one color each wherever they appear. The gray is dark enough for its label to read
# on white (11.4:1) and as far from the blue in lightness as the old light gray was (2.0:1).
SUBJECT <- MTA_CHART[["blue"]]; COMPARE_GRAY <- "#3a3a3a"
# Green and gold darkened (same hue, lower lightness) until each line's label reads on white at 4.5:1;
# the MTA's own #6A9551 and #E7A13D gave 3.5 and 2.2.
# The four boroughs' lines, told apart in every pair, for colorblind readers too, with a name at each line's
# end. None is the map's red or blue for behind and ahead.
BORO_COL <- c(Bronx = "#A8480A", Brooklyn = "#1E7B4F", Manhattan = "#1F4E9E", Queens = "#A855B5")
PART_COL <- c("Weekdays" = MTA_CHART[["blue"]], "Weekends" = "#57813F", "Off-peak" = "#A56900",
  "Rush hours" = NAVY_DEEP)
# The time-of-day grid: the five periods of the day and the whole day, named and timed as the column heads;
# cells shaded by points above or below the whole subway at the same time, in fixed 5-point steps on the
# map's colors.
TOD_GRID <- data.table(time_of_day = c("am_peak", "midday", "pm_peak", "evening", "overnight", "all_day"),
                       name = c("AM rush", "Midday", "PM rush", "Evening", "Night", "All day"),
                       hours = c("6–10", "10–4", "4–8", "8–12", "12–6", ""))
TOD_STEPS <- c(-15, -10, -5, 0, 5, 10, 15)
tod_fill <- function(g) ifelse(is.na(g), "#f1f1f1", MAP_DIV8[findInterval(g, TOD_STEPS) + 1])
# #111 reads on every light step at 5:1 or more
tod_ink <- function(fill) ifelse(fill %in% c(MAP_RED4[3:4], MAP_ABOVE4[3:4]), "#ffffff", "#111111")

# ---- Choices -------------------------------------------------------------------------------------
MEASURES <- c("Recovery" = "recovery", "Ridership" = "ridership")
# The comparisons are picked with the days (Weekends vs weekdays) or, under weekdays, the time of day
# (Rush vs off-peak), for either measure. Each view below has two halves (day
# type, time of day). Recovery: the second half's recovery minus the first's, in points (shown as %).
# Ridership: the second half's entries as a percent difference from the first's; rush vs off-peak per
# hour, since rush hours and off-peak cover different numbers of hours (TOD_HOURS, read from the query
# that pulled the data).
MEASURE_PARTS <- list(
  weekend_gap = list(base = "recovery", a = c("weekday", "all_day"), b = c("weekend", "all_day"), a_lab = "Weekdays",
    b_lab = "Weekends",
                     per_hour = FALSE, short = "Weekends vs weekdays", when = "all day",
                       phrase = "weekend vs. weekday"),
  rush_gap = list(base = "recovery", a = c("weekday", "off_peak"), b = c("weekday", "rush"), a_lab = "Off-peak",
    b_lab = "Rush hours",
                  per_hour = FALSE, short = "Rush vs off-peak", when = "weekdays",
                    phrase = "weekday rush-hour vs. off-peak"),
  weekend_gap_rid = list(base = "ridership", a = c("weekday", "all_day"), b = c("weekend", "all_day"),
    a_lab = "Weekdays", b_lab = "Weekends",
                         per_hour = FALSE, short = "Weekends vs weekdays", when = "all day",
                           phrase = "weekend vs. weekday",
                         legend = "Weekend entries against weekday entries"),
  rush_gap_rid = list(base = "ridership", a = c("weekday", "off_peak"), b = c("weekday", "rush"), a_lab = "Off-peak",
    b_lab = "Rush hours",
                      per_hour = TRUE, short = "Rush vs off-peak", when = "weekdays",
                        phrase = "weekday rush-hour vs. off-peak",
                      legend = "Weekday rush-hour entries an hour against off-peak entries an hour"))
is_cmp <- function(m) m %in% names(MEASURE_PARTS)
base_of <- function(m) if (is_cmp(m)) MEASURE_PARTS[[m]]$base else m
view_name <- function(m) if (is_cmp(m)) sprintf("%s, %s", names(MEASURES)[MEASURES == base_of(m)],
  tolower(MEASURE_PARTS[[m]]$short)) else names(MEASURES)[MEASURES == m]
# The view for a measure and a comparison (NULL = none): "rush_gap" under recovery, "rush_gap_rid" under ridership.
view_key <- function(base, cmp) if (is.null(cmp)) base else paste0(cmp, if (base == "ridership") "_rid" else "")
# A comparison's two halves, as shown: recovery, or entries a day (an hour for rush vs off-peak).
part_head <- function(p) if (p$base == "recovery") "Recovery" else if (p$per_hour) "Entries an hour" else
  "Entries a day"
fmt_part <- function(p, x) if (p$base == "recovery") fmt_pct(x) else fmt_n(x)
part_cols <- function(p) if (p$base == "recovery") c(p$a_lab, p$b_lab) else sprintf("%s (%s)", c(p$a_lab, p$b_lab),
  if (p$per_hour) "an hour" else "a day")
# The definition under each figure's title, and the ridership source under it.
# The three recovery definitions are the public map's; the three ridership ones show only in the fuller version.
# RECOVERY_SHORT heads the whole subway's card beside the map too.
RECOVERY_SHORT <- "Taps and swipes into the subway on an average day, as a share of 2019."
MEASURE_DEF <- c(recovery = RECOVERY_SHORT,
                 ridership = "Average daily entries.",
                 weekend_gap = "Weekend recovery minus weekday recovery. Above 0, weekends have come back more than weekdays.",
                 rush_gap = sprintf("Rush-hour recovery minus recovery the rest of the weekday. Below 0, rush hours have come back less. Rush hours are %s.", TOD_NOTE[["rush"]]),
                 weekend_gap_rid = "Average weekend-day entries compared with average weekday entries. Below 0, weekends are quieter.",
                 rush_gap_rid = sprintf("Entries an hour in weekday rush hours (%s) compared with the rest of the day. Above 0, rush hours are busier.", TOD_NOTE[["rush"]]))
ALL_DAYS_DEF <- "All days is every rider divided by every day."
# The map's subheaders, one for each of its eight views. They describe the latest year's recovery.
MAP_SUB <- c(
  all_days = "Recovery is lowest in the Bronx, Upper Manhattan, and Southeast Brooklyn.",
  weekday = "Weekday ridership has recovered less than weekend ridership throughout most of the system.",
  rush = "Rush hours have recovered less than any other time of the week.",
  am_peak = "Morning rush recovery is especially high on the East Side of Midtown and along the 7 train in Queens, and lowest in the Bronx and the Rockaways.",
  pm_peak = "Evening rush recovery is highest in North Brooklyn, and lowest in the Financial District and the Bronx.",
  rush_gap = "The vast majority of subway stations have had lower recovery during rush hour times than off-peak weekday times.",
  weekend = "Weekend recovery has been more robust throughout most of the system, with many stations surpassing 2019 ridership.",
  weekend_gap = "Weekend recovery has outpaced weekday recovery the most in Midtown and downtown Manhattan and the nearby neighborhoods in Brooklyn and Queens.")
# The hours behind a time of day, said once under the title.
TOD_DEF <- c(all_day = "", rush = sprintf("Rush hours are %s.", TOD_NOTE[["rush"]]),
             am_peak = sprintf("The AM rush is %s.", TOD_NOTE[["am_peak"]]),
               pm_peak = sprintf("The PM rush is %s.", TOD_NOTE[["pm_peak"]]))
# 2019 is the MTA's published average for days. Times of day and single months have no published 2019, so they use
# the hourly file's, and the line says how many of 2019's riders that file is missing (data.R works it out).
RIDERSHIP_SOURCE <- sprintf("MTA Subway Hourly Ridership (data.ny.gov), %s through %s, paid entries only. 2019 is the MTA\u2019s published average for each station. Times of day and single months compare hourly counts from both years. The 2019 hourly counts are missing about %s of riders, so those shares run slightly high. The MTA\u2019s seven holidays are left out of weekdays and weekends.",
                            format(month_date(LATEST_12[1]), "%B %Y"), format(month_date(LATEST_12[12]), "%B %Y"),
                              fmt_pct(MISSING_2019))
# The page's one note, at the very bottom, for the map and the table both. Every figure in it is worked out in data.R.
NOTE_SOURCE <- sprintf("MTA Subway Hourly Ridership (data.ny.gov), %s through %s. It counts riders who paid, as they enter.",
                        format(month_date(LATEST_12[1]), "%B %Y"), format(month_date(LATEST_12[12]), "%B %Y"))
NOTES <- list(
  "2019" = "For whole days, each station is compared with the MTA\u2019s published average for 2019.",
  "Times of day and single months" = sprintf("The MTA doesn\u2019t publish 2019 averages for these, so both years come from its hourly counts. The 2019 hourly counts are about %.0f million riders, or %s, short of the MTA\u2019s total for that year. The missing riders most likely used paper single-ride tickets, or came from the AirTrain at Howard Beach. Nothing is added to make up for them, so these percentages run high: for the whole subway, by about %.1f points on weekdays and %.1f on weekends. Howard Beach has no figures for these, because too many of its 2019 riders are missing.",
                                             MISSING_2019_RIDERS / 1e6, fmt_pct(MISSING_2019), READS_HIGH[["weekday"]],
                                               READS_HIGH[["weekend"]]),
  "Closed stations" = "A day a station was closed counts as a day with no riders, in both years, as it does in the MTA\u2019s averages.",
  "Holidays" = "Weekdays and weekends leave out seven holidays, as the MTA\u2019s averages do: New Year\u2019s Day, Presidents\u2019 Day, Memorial Day, July 4, Labor Day, Thanksgiving, and Christmas.",
  "Neighborhoods" = "NYC Planning\u2019s 2020 areas. Each station counts in the one holding most of its entrances.",
  "On the map" = "The bigger a station\u2019s circle, the more riders it had in 2019. A dashed ring means work disrupted the station that year, and its card says how.",
  "Subway lines" = "From the MTA. Each station shows the lines that stop there in the daytime.")
# The latest period is the last 12 months, and says so, until it is a whole calendar year. The source line gives
# its exact months.
is_year <- function(y) all(substr(YEAR_MONTHS(y), 1, 4) == as.character(y))
year_label <- function(y) if (is_year(y)) as.character(y) else "Last\u00a012\u00a0months"
# The same inside a phrase, for headings that read aloud: "in 2025", or "in the last 12 months". The number never
# splits from its words.
in_year <- function(y) if (is_year(y)) sprintf("in\u00a0%s", y) else "in the last\u00a012\u00a0months"
YEAR_CHOICES <- setNames(as.character(rev(YEARS)), vapply(rev(YEARS), year_label, ""))
NTA_WITH_STATIONS <- unique(nta_sum[, .(nta_code, nta_name, borough)])[order(nta_name)]

# ---- Values for a measure, year, day type and time of day ----------------------------------------
# One row per station or neighborhood for the year (station_year / nta_year: riders on an average day of the
# last 12 months or of a year, against 2019). v is what the map shows; rec, now, base what it is made of; for the two
# comparisons, part_a and part_b are the two halves as shown (recovery, or entries a day or an hour).
rec_rows <- function(level, yr, day, td) {
  x <- if (level == "station") st_year else nta_year
  x <- x[year == as.integer(yr) & day_type == day & time_of_day == td]
  data.table(id = if (level == "station") x$station_complex_id else x$nta_code,
             rec = as_shown_pct(x$recovery), now = as_shown_n(x$avg_daily_entries),
               base = as_shown_n(x$avg_daily_entries_2019))
}
# A comparison's halves as shown (part_a, part_b) and its value v: recovery in points, or entries as a
# percent difference (per hour where the halves cover different hours).
cmp_parts <- function(p, x) {
  # (rounded to 6 places so a difference of two rounded shares, such as 73% - 78%, is exactly -5)
  if (p$base == "recovery") return(x[, `:=`(part_a = rec_a, part_b = rec_b)][,
    v := round(100 * (part_b - part_a), 6)][])
  ha <- if (p$per_hour) TOD_HOURS[[p$a[2]]] else 1; hb <- if (p$per_hour) TOD_HOURS[[p$b[2]]] else 1
  x[, `:=`(part_a = as_shown_n(now_a / ha), part_b = as_shown_n(now_b / hb))][,
    v := fifelse(part_a > 0, 100 * (part_b / part_a - 1), NA_real_)][]
}
place_values <- function(level, meas, yr, day, td) {
  if (!is_cmp(meas)) {
    r <- rec_rows(level, yr, day, td)
    return(r[, v := if (meas == "recovery") rec else now][])
  }
  p <- MEASURE_PARTS[[meas]]
  r <- merge(rec_rows(level, yr, p$a[1], p$a[2]), rec_rows(level, yr, p$b[1], p$b[2]), by = "id",
    suffixes = c("_a", "_b"))
  cmp_parts(p, r)[, `:=`(rec = rec_b, now = now_b, base = base_b)][]
}
system_values <- function(meas, yr, day, td) {
  g <- function(d, t) sys_year[year == as.integer(yr) & day_type == d & time_of_day == t,
                               .(recovery = as_shown_pct(recovery), avg_daily_entries = as_shown_n(avg_daily_entries),
                                 avg_daily_entries_2019 = as_shown_n(avg_daily_entries_2019))]
  if (!is_cmp(meas)) {
    x <- g(day, td)
    return(list(v = if (meas == "recovery") x$recovery else x$avg_daily_entries, rec = x$recovery,
                now = x$avg_daily_entries, base = x$avg_daily_entries_2019))
  }
  p <- MEASURE_PARTS[[meas]]; a <- g(p$a[1], p$a[2]); b <- g(p$b[1], p$b[2])
  as.list(cmp_parts(p, data.table(rec_a = a$recovery, rec_b = b$recovery, now_a = a$avg_daily_entries,
    now_b = b$avg_daily_entries)))
}
# Month by month for one place (or the whole subway): the measure's monthly value v.
month_rows <- function(kind, id, d, t) {
  x <- switch(kind,
    station = st_month[station_complex_id == id & day_type == d & time_of_day == t,
                       .(ym, year, rec = recovery, now = avg_daily_entries, base = baseline_avg_daily_entries,
                         low = low_coverage)],
    nta = nta_mon[nta_code == id & day_type == d & time_of_day == t,
                  .(ym, year, rec = recovery, now = avg_daily_entries, base = baseline_avg_daily_entries,
                    low = low_coverage)],
    system = sys_month[day_type == d & time_of_day == t, .(ym, year, rec = recovery, now = avg_daily_entries,
      base = avg_daily_entries_2019, low = FALSE)])
  x[low == TRUE, `:=`(rec = NA_real_, now = NA_real_)][order(ym)]
}
monthly_series <- function(kind, id, meas, day, td) {
  if (!is_cmp(meas)) {
    x <- month_rows(kind, id, day, td)
    return(x[, v := if (meas == "recovery") rec else now][])
  }
  p <- MEASURE_PARTS[[meas]]
  x <- merge(month_rows(kind, id, p$a[1], p$a[2]), month_rows(kind, id, p$b[1], p$b[2]), by = c("ym", "year"),
    suffixes = c("_a", "_b"))
  cmp_parts(p, x)
}

# ---- Color scales --------------------------------------------------------------------------------

# The map uses stepped scales: a handful of round-numbered bins, one color each, shown as a bar legend.
NA_FILL <- "#f0f0f0"
MINUS <- "−"
fmt_signed <- function(x) ifelse(round(x, 1) == 0, "0",
  paste0(ifelse(x > 0, "+", MINUS), sub("\\.0$", "", formatC(abs(x), format = "f", digits = 1))))
fmt_compact <- function(x) ifelse(abs(x) >= 1e6, paste0(signif(x / 1e6, 2), "M"),
                           ifelse(abs(x) >= 1e3, paste0(signif(x / 1e3, 2), "k"), as.character(signif(x, 2))))
bin_scale <- function(breaks, ramp, fmt, transform = identity) {
  k <- length(breaks) - 1
  cols <- if (length(ramp) == k) ramp else ramp[round(seq(1, length(ramp), length.out = k))]  # spread over the ramp
  pal <- colorBin(cols, domain = range(breaks), bins = breaks, na.color = NA_FILL)
  lo <- breaks[1]; hi <- tail(breaks, 1); eps <- (hi - lo) * 1e-6
  list(breaks = breaks, colors = pal((head(breaks, -1) + breaks[-1]) / 2), fmt = fmt,
       fill = function(x) { t <- transform(x); ifelse(is.na(t), NA_FILL, pal(pmin(hi - eps, pmax(lo + eps, t)))) })
}
# Eight bins centered on 0, four a side, the narrowest round step that covers 90% of the values, so most
# places spread across the steps rather than sitting in the middle two; the ends are open.
div_breaks <- function(v, steps) {
  q <- quantile(abs(v), 0.90, na.rm = TRUE, names = FALSE)
  s <- steps[which(4 * steps >= q)[1]]; if (is.na(s)) s <- tail(steps, 1)
  seq(-4 * s, 4 * s, by = s)
}
# At most five bins with round breaks across the middle 90% of the values; the ends are open.
seq_breaks <- function(v) {
  r <- quantile(v, c(0.05, 0.95), na.rm = TRUE, names = FALSE)
  if (r[1] == r[2]) r <- r + c(-1, 1) * max(abs(r[1]) * 0.1, 1e-3)
  for (n in 5:1) { b <- pretty(r, n); if (length(b) - 1 <= 5) return(b) }
  b
}
# Recovery: eight steps centered on the whole subway's recovery for the same days, time and period,
# four a side, as wide as the narrowest round step (2.5, 5, 10 or 20 points) that covers 90% of the
# values; the ends are open.
recovery_scale <- function(v, center) {
  sc <- bin_scale(center + div_breaks(100 * (v - center), c(2.5, 5, 10, 20)) / 100, MAP_DIV8,
                  function(x) paste0(round(100 * x), "%"))
  sc$center <- center; sc$center_label <- "whole subway"
  sc
}
# Stations and neighborhoods share one scale (set from both), so a circle and its neighborhood's
# shading mean the same thing, and colors don't shift when the map zooms in.
# Ridership: average daily entries on a log scale, at round numbers (500, 1k, 2k, 5k, ...) across the
# middle 90% of the values; the blue ramp, which the recovery and census scales don't use.
MAP_BLUE5 <- SEQ[2:6]
ridership_scale <- function(v) {
  r <- quantile(v[v > 0], c(0.05, 0.95), na.rm = TRUE, names = FALSE)
  nice <- as.vector(outer(c(1, 2, 5), 10^(2:7)))
  inner <- sort(nice[nice >= r[1] & nice <= r[2]])
  while (length(inner) > 4) inner <- inner[seq(1, length(inner), by = 2)]
  if (length(inner) < 2) inner <- signif(r, 1)
  tr <- function(x) log10(pmax(x, 1))
  bin_scale(tr(c(inner[1] / 10, inner, tail(inner, 1) * 10)), MAP_BLUE5, function(b) fmt_compact(round(10^b)), tr)
}
# The comparison measures: eight steps centered on 0 (no difference), four a side, labeled "−5%".
GAP_CENTER <- 0
fmt_gap <- function(x) ifelse(is.na(x), "—", paste0(fmt_signed(round(x)), "%"))
# Ridership's percent differences run wider (rush hours carry two to three times the entries an hour of
# off-peak), so their steps go up to 100. Entries can't fall by more than 100%, so steps wholly below
# -100 are left off the scale; the rest keep their colors.
gap_scale_map <- function(v, base = "recovery") {
  steps <- if (base == "ridership") c(5, 10, 20, 25, 50, 75, 100) else c(2, 5, 10, 20)
  b <- GAP_CENTER + div_breaks(v - GAP_CENTER, steps); ramp <- MAP_DIV8
  if (base == "ridership") {
    possible <- tail(b, -1) > -100
    b <- pmax(b[c(possible, TRUE)], -100); ramp <- ramp[possible]
  }
  sc <- bin_scale(b, ramp, fmt_gap)
  sc$center <- GAP_CENTER
  sc
}
map_scale <- function(meas, v, center) switch(meas,
  recovery = recovery_scale(v, center), ridership = ridership_scale(v), gap_scale_map(v, base_of(meas)))
# The key's title. NULL for recovery and its comparisons, whose definition sits just above the key.
map_legend_title <- function(meas) if (meas == "ridership") "Entries on an average day" else
  MEASURE_PARTS[[meas]]$legend


# A bar legend: the bins side by side, their inner edges labeled underneath.
bar_legend <- function(sc, title, swatch = NULL) {
  n <- length(sc$colors); inner <- sc$breaks[-c(1, n + 1)]
  show <- if (n > 8) seq_along(inner) %% 2 == 0 else rep(TRUE, length(inner))  # thin crowded labels
  mid <- if (!is.null(sc$center)) which.min(abs(inner - sc$center)) else 0  # the whole subway's tick
  ticks <- lapply(which(show), function(i) span(class = if (i == mid) "ctr" else NULL,
                                                style = sprintf("left:%.3f%%", 100 * i / n), sc$fmt(inner[i]),
                                                if (i == mid && !is.null(sc$center_label)) tagList(tags$br(),
                                                  sc$center_label)))
  div(class = "bar-legend", if (!is.null(title)) div(class = "ttl", title),
              div(class = "bar", lapply(sc$colors, function(cl) div(style = sprintf("background:%s", cl)))),
              div(class = if (mid && !is.null(sc$center_label)) "ticks tall" else "ticks", ticks),
              if (!is.null(swatch)) div(class = "swatch", tags$i(style = sprintf("background:%s", swatch[[1]])),
                swatch[[2]]))
}
add_bar_legend <- function(map, sc, title, position = "bottomright", swatch = NULL)
  addControl(map, html = as.character(bar_legend(sc, title, swatch)), position = position, className = "bar-legend-ctl",
    layerId = "legend")

# The big number on a hover card or the side card: the mapped value, colored by which side of the whole
# subway it is on (ridership has no center, so it stays in ink).
# level: ink
side_col <- function(v, center) ifelse(is.na(v) | is.na(center) | v == center, INK,
  ifelse(v < center, MAP_RED4[4], MAP_ABOVE4[4]))
big_for <- function(meas, v, center = NA) {
  n <- length(v)
  switch(meas,
    recovery = list(num = fmt_pct(v), lab = ifelse(is.na(v), "no figure", "of 2019"), col = side_col(v, center)),
    ridership = list(num = ifelse(is.na(v), "—", fmt_compact(round(v))), lab = rep("entries a day", n),
      col = rep(INK, n)),
    list(num = fmt_gap(v), lab = rep("", n), col = side_col(v, center)))
}
# A hover card: title, where it is (HTML, so it can carry route bullets; escape plain text first), a
# two-row table (2019 against the year, or the comparison's two halves), and the big number.
tip_cards <- function(title, sub, head, lab1, val1, lab2, val2, big, empty, extra = NULL) {
  rows <- ifelse(empty, '<div class="tip-none">No subway station here</div>',
    sprintf('<table><tr><th></th><th>%s</th></tr><tr><td>%s</td><td>%s</td></tr><tr><td>%s</td><td>%s</td></tr></table>',
            head, lab1, val1, lab2, val2))
  big_html <- ifelse(big$num == "—", "",
    sprintf('<div class="tip-big" style="color:%s"><div class="num">%s</div>%s</div>',
            big$col, big$num, ifelse(nzchar(big$lab), sprintf('<div class="lab">%s</div>', htmlEscape(big$lab)), "")))
  html <- sprintf('<div class="tip-title">%s</div><div class="tip-sub">%s</div><div class="tip-body">%s%s</div>%s',
                  htmlEscape(title), sub, rows, big_html, if (is.null(extra)) "" else extra)
  lapply(html, HTML)
}
# The table rows of a hover card for a measure: values from place_values().
tip_rows <- function(meas, x, day, yr) {
  if (meas %in% c("recovery", "ridership"))
    return(list(head = sprintf("Average %s", DAY_WORD[[day]]), lab1 = "2019", val1 = fmt_n(x$base),
                lab2 = year_label(as.integer(yr)), val2 = fmt_n(x$now)))
  p <- MEASURE_PARTS[[meas]]
  list(head = part_head(p), lab1 = p$a_lab, val1 = fmt_part(p, x$part_a), lab2 = p$b_lab, val2 = fmt_part(p, x$part_b))
}

# A hover card opens toward the map's middle, 75 pixels above center on the pointer, so it clears the map's
# bottom edge; look.css hangs it below the pointer where it would cross the top edge.
TIP_OPTIONS <- labelOptions(className = "tip-card", direction = "auto", offset = c(18, -75), opacity = 1,
  textsize = "14px")
# every neighborhood with a station; the recovery map fits it to its own size
CITY_BOX <- c(west = -74.035, south = 40.572, east = -73.745, north = 40.910)
# The furthest out either map zooms: the whole city is 325 pixels tall there, so it fills a phone's map and is
# half its opening size on a computer. Without a limit, scrolling the page over the map shrank it to a dot.
MIN_ZOOM <- 10
# Zoom levels for showing a layer only zoomed in (13 and up) or out: leaflet matches the map's zoom
# against this list exactly, and the map zooms in quarter steps, so every quarter step is listed.
ZOOM_IN <- seq(13, 20, by = 0.25)
ZOOM_OUT <- seq(0, 12.75, by = 0.25)

# The map library (Leaflet) puts a link to itself in the corner; its license doesn't ask for one, so its
# corner credit is switched off (attributionControl = FALSE). The basemap's credit, which Esri's terms
# require, goes back in the same corner and style, worded as the tile provider's own definition words it.
ESRI_CREDIT <- local({
  e <- leaflet.providers::providers_default()$providers_details$Esri
  sub("{attribution.Esri}", e$options$attribution, e$variants$WorldGrayCanvas$options$attribution, fixed = TRUE)
})
add_basemap_credit <- function(map) addControl(map, HTML(ESRI_CREDIT), position = "bottomright",
  className = "leaflet-control-attribution")

# ---- Plot styling --------------------------------------------------------------------------------
style_plot <- function(p, ytitle = "", ytick = NULL, xtitle = "", hover = "x unified") {
  p <- p |>
    layout(font = list(family = FONT, color = INK, size = 12), paper_bgcolor = SURF, plot_bgcolor = SURF,
           xaxis = list(title = list(text = xtitle, font = list(color = INK2)), gridcolor = GRID, linecolor = AXIS,
                        zeroline = FALSE, tickfont = list(color = INK2)),
           yaxis = list(title = list(text = ytitle, font = list(color = INK2)), gridcolor = GRID, zeroline = FALSE,
             ticks = "outside", ticklen = 4, tickcolor = SURF,
                        tickformat = ytick, tickfont = list(color = INK2)),
           hovermode = hover, legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom",
             font = list(color = INK)),
           margin = list(l = 60, r = 20, t = 10, b = 40)) |>
    config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d", "toggleSpikelines"))
  # On Connect Cloud, plotly would otherwise write the page's full address into each chart, and the browser
  # would ask the host for the whole page again at every new view; the host then started extra copies of
  # the app until it ran out of memory. It is added after
  # plotly builds the chart because the R package doesn't list this plotly.js setting and would warn each time.
  p$preRenderHook <- function(chart) {
    chart <- plotly_build(chart)
    chart$x$config[["_baseUrl"]] <- ""
    chart
  }
  p
}

# ---- UI ------------------------------------------------------------------------------------------
card_ttl <- function(title, ...) card_header(div(class = "fig-head", div(class = "fig-ttl", title), ...))
card_note <- function(...) div(class = "small text-muted", style = "margin-top: 4px;", ...)
seg <- function(id, choices, selected = NULL) div(class = "seg", radioButtons(id, NULL, choices, selected = selected,
  inline = TRUE))

# Filters for the whole page, in one row: the days, All days first and the default, with Weekends vs weekdays;
# under weekdays the time of day, with Rush vs off-peak. The public map shows recovery for the latest year. The
# fuller version (PUBLIC is FALSE) adds the measure (recovery or ridership) and the year.
filter_bar <- div(class = "filter-bar",
  if (!PUBLIC) seg("measure", MEASURES),
  div(class = "day-group",
    seg("day", c("All days" = "all_days", "Weekdays" = "weekday", "Weekends" = "weekend",
      "Weekends vs weekdays" = "weekend_gap"),
        selected = "all_days"),
    conditionalPanel("input.day == 'weekday'", div(class = "sub-seg sub-weekday",
      seg("tod", c("All day" = "all_day", "Rush hours" = "rush", "Rush vs off-peak" = "rush_gap")),
      conditionalPanel("input.tod == 'rush'", div(class = "sub-seg sub-rush",
        seg("rush", c("Both" = "rush", "AM" = "am_peak", "PM" = "pm_peak"))))))),
  if (!PUBLIC) div(class = "period-pick", selectInput("year", NULL, YEAR_CHOICES, selectize = FALSE)))

ui <- page_navbar(
  title = if (PUBLIC) "How the New York City Subway has recovered since the pandemic" else "Subway recovery workbench",
  id = "tab",
  fillable = FALSE,
  theme = bs_theme(version = 5, primary = INK, "font-size-base" = "0.875rem",
                   base_font = font_collection("Libre Franklin", "Helvetica Neue", "Arial", "sans-serif")),
  # embed_css hides the title bar when the map sits inside a page that already has its title (?embed=1).
  header = tagList(tags$head(tags$link(rel = "stylesheet", href = FONT_LINK), tags$style(HTML(APP_CSS)),
                             # one tab needs no tab
                             if (PUBLIC) tags$style(HTML("body.bslib-page-navbar > .navbar .navbar-header > .navbar-toggle, body.bslib-page-navbar > .navbar .navbar-header ~ .navbar-collapse.collapse, body.bslib-page-navbar > .navbar .navbar-nav { display: none !important; }"))), uiOutput("embed_css")),
  nav_panel("Recovery", value = "map",
    # Two panels with shared edges inside: the map with its buttons, headline figures and side card; the table.
    div(class = "panel",
      filter_bar,
      div(class = "joined",
        div(card(full_screen = TRUE, fill = FALSE, class = "map-card",  # fill = FALSE keeps the map its own height
          # Each figure: its title (where the claim goes on the site), the measure's definition in italic,
          # then its controls; the source and notes go under the figure.
          card_header(div(class = "fig-head",
            div(class = "fig-ttl", textOutput("map_ttl", inline = TRUE)),
            div(class = "fig-sub", textOutput("map_sub", inline = TRUE)),
            div(class = "fig-def", uiOutput("map_def", inline = TRUE)),
            uiOutput("map_legend"),
            uiOutput("map_back"))),
          card_body(fill = FALSE, leafletOutput("map", height = 556)))),
        div(class = "side-col",
          card(fill = FALSE, class = "map-side", card_header(uiOutput("card_title")),
            card_body(fill = FALSE, uiOutput("map_card"), uiOutput("card_tod"),
              div(class = "side-h", textOutput("months_title", inline = TRUE)),
                plotlyOutput("card_months", height = 160),
              div(class = "side-h", "Month by month since 2020"), plotlyOutput("card_trend", height = 200)))))),
    div(class = "panel",
      card(full_screen = TRUE, class = "table-card",
        card_header(div(class = "fig-head",
          div(class = "fig-ttl", textOutput("tbl_title", inline = TRUE)),
          div(class = "fig-def", textOutput("tbl_def", inline = TRUE)),
          div(class = "fig-tools",
            seg("tbl_level", c("Stations" = "station", "Neighborhoods" = "nta")),
            selectInput("tbl_borough", NULL, c("All boroughs" = "", BOROUGHS), selectize = FALSE),
            downloadLink("tbl_download", "CSV")))),
        reactableOutput("tbl"))),
    div(class = "panel notes", id = "notes", fig_src(NOTE_SOURCE, more = NOTES))
  ),
)

# ---- Server --------------------------------------------------------------------------------------
NTA_STATIONS <- stations[, .N, by = nta_code]
# The stations that work disrupted in 2019 (station_mark), whose number is the real one. Weekdays leave out those
# disrupted only on weekends.
MARKED <- function(day) st_mark[mark == "disrupted 2019" & !(day == "weekday" & weekend_only), station_complex_id]
DISRUPTED_NOTE <- "border: 1px dashed #1a1a1a; padding: 6px 10px; margin: 6px 0; font-size: 13px;"

server <- function(input, output, session) {

  # -- The view in the URL -------------------------------------------------------------------------
  restored <- reactiveVal(FALSE)
  sel <- reactiveValues(kind = NULL, id = NULL)   # what the side card shows (nothing picked = the whole subway)
  focus <- reactiveVal(NULL)                      # the neighborhood the map is zoomed in to
  embed <- reactiveVal(FALSE)                     # shown inside another page (?embed=1)
  # Inside a page, the space at the bottom
  # lets the table's page buttons scroll clear of the host's badge, which sits in the frame's lower right corner.
  output$embed_css <- renderUI(if (embed()) tags$style(HTML(".navbar { display: none; } .bslib-page-navbar > .container-fluid { max-width: none; padding: 0; } .panel:last-child { margin-bottom: 0; } @media (min-width: 761px) { .bslib-page-navbar > .container-fluid { padding-bottom: 48px; } }")))
  observeEvent(session$clientData$url_search, once = TRUE, {
    q <- parseQueryString(session$clientData$url_search)
    pick <- function(v, choices) if (!is.null(v) && all(strsplit(v, ",")[[1]] %in% choices)) strsplit(v, ",")[[1]] else
      NULL
    # links from before 2026-12-20 named the comparison as the measure
    if (!is.null(pick(q$measure, c(MEASURES, "weekend_gap", "rush_gap")))) {
      updateRadioButtons(session, "measure", selected = if (q$measure %in% MEASURES) q$measure else "recovery")
      if (q$measure == "weekend_gap") updateRadioButtons(session, "day", selected = "weekend_gap")
      if (q$measure == "rush_gap") { updateRadioButtons(session, "day", selected = "weekday")
        updateRadioButtons(session, "tod", selected = "rush_gap") }
    }
    if (!is.null(pick(q$day, c("all_days", "weekday", "weekend", "weekend_gap")))) updateRadioButtons(session, "day",
      selected = q$day)
    if (!is.null(pick(q$tod, c("all_day", "rush", "am_peak", "pm_peak", "rush_gap")))) {
      updateRadioButtons(session, "tod", selected = if (q$tod %in% c("all_day", "rush_gap")) q$tod else "rush")
      if (!q$tod %in% c("all_day", "rush_gap")) updateRadioButtons(session, "rush", selected = q$tod)
    }
    if (!is.null(pick(q$year, YEAR_CHOICES))) updateSelectInput(session, "year", selected = q$year)
    st <- pick(q$station, stations$station_complex_id); nt <- pick(q$nta, nta_shapes$nta_code)
    if (!is.null(st)) { sel$kind <- "station"; sel$id <- st[1]; focus(stations[station_complex_id == st[1]]$nta_code) }
    else if (!is.null(nt)) { sel$kind <- "nta"; sel$id <- nt[1]; focus(nt[1]) }
    if (!is.null(pick(q$level, c("station", "nta")))) updateRadioButtons(session, "tbl_level", selected = q$level)
    if (identical(q$embed, "1")) embed(TRUE)
    restored(TRUE)
  })
  current_query <- reactive({
    v <- list(tab = input$tab, measure = input$measure, year = input$year, day = input$day)
    if (identical(input$day, "weekday")) v$tod <- if (identical(input$tod, "rush_gap")) "rush_gap" else tod()
    if (identical(sel$kind, "station")) v$station <- sel$id else v$nta <- focus()
    if (!identical(input$tbl_level, "station")) v$level <- input$tbl_level
    if (embed()) v$embed <- "1"   # kept, so a reload inside the page stays without the title bar
    v <- v[vapply(v, function(s) !is.null(s) && length(s) == 1 && nzchar(s), TRUE)]
    paste0("?", paste(names(v), vapply(v, URLencode, "", reserved = TRUE), sep = "=", collapse = "&"))
  })
  observe({ req(restored()); updateQueryString(current_query(), mode = "replace") })

  # -- What is being shown -------------------------------------------------------------------------
  # recovery or ridership; an old public link to ridership opens recovery
  base_meas <- reactive(if (PUBLIC) "recovery" else req(input$measure))
  # The comparison picked with the days or the time of day, if any.
  cmp <- reactive({
    d <- req(input$day)
    if (d == "weekend_gap") "weekend_gap" else if (d == "weekday" && identical(input$tod, "rush_gap")) "rush_gap" else
      NULL
  })
  meas <- reactive(view_key(base_meas(), cmp()))   # what the page shows: a measure, or a measure's comparison
  # the latest year on the public map; an old public link to another year opens it too
  yr <- reactive(if (PUBLIC) YEAR_CHOICES[[1]] else req(input$year))
  # Days and time of day: the picked ones for recovery and ridership; the comparison measures fix their own.
  eff_day <- reactive(if (is.null(cmp())) req(input$day) else "weekday")
  # The days whose 2019 disruption matters to the view: weekends vs weekdays rests on both kinds, so all of them.
  mark_day <- reactive(if (identical(cmp(), "weekend_gap")) "all_days" else eff_day())
  tod <- reactive({
    if (!is.null(cmp()) || !identical(input$day, "weekday")) return("all_day")
    req(input$tod)
    if (input$tod == "all_day") "all_day" else req(input$rush)   # rush (both), am_peak or pm_peak
  })
  st_vals <- reactive(place_values("station", meas(), yr(), eff_day(), tod()))
  nt_vals <- reactive(place_values("nta", meas(), yr(), eff_day(), tod()))
  sys_vals <- reactive(system_values(meas(), yr(), eff_day(), tod()))
  center <- reactive(switch(meas(), ridership = NA_real_, recovery = sys_vals()$v, GAP_CENTER))
  fmt_v <- function(v) switch(meas(), recovery = fmt_pct(v), ridership = fmt_n(v), fmt_gap(v))
  days_text <- reactive({
    if (is_cmp(meas())) return(MEASURE_PARTS[[meas()]]$when)
    if (tod() == "all_day") tolower(DAY_LABEL[[eff_day()]])
    else sprintf("weekday %s (%s)", sub("^Rush", "rush", names(TOD_CHOICES)[TOD_CHOICES == tod()]), TOD_NOTE[[tod()]])
  })
  # "All days in the last 12 months"
  when_line <- reactive({ d <- if (is_cmp(meas())) MEASURE_PARTS[[meas()]]$short else days_text()
    sprintf("%s%s %s", toupper(substr(d, 1, 1)), substring(d, 2), in_year(as.integer(yr()))) })
  # The view in plain words, for titles: "Recovery", "Weekday rush-hour ridership", "Weekend vs. weekday recovery".
  view_phrase <- reactive({
    m <- meas(); noun <- tolower(names(MEASURES)[MEASURES == base_of(m)])
    lead <- if (is_cmp(m)) MEASURE_PARTS[[m]]$phrase
            else switch(eff_day(), all_days = "", weekend = "weekend",
                        weekday = switch(tod(), all_day = "weekday", rush = "weekday rush-hour",
                          am_peak = "weekday AM rush", pm_peak = "weekday PM rush"))
    x <- trimws(paste(lead, noun))
    paste0(toupper(substr(x, 1, 1)), substring(x, 2))
  })

  # The map's and the table's headings, for "neighborhood" or "station": what is compared with what, as said aloud.
  heading <- function(who) {
    m <- meas(); y <- as.integer(yr())
    days <- switch(eff_day(), all_days = "", weekend = "weekend ",
                   weekday = switch(tod(), all_day = "weekday ", rush = "weekday rush-hour ",
                     am_peak = "weekday AM rush ", pm_peak = "weekday PM rush "))
    switch(m,
      recovery = sprintf("Each %s\u2019s %sridership %s compared with\u00a02019", who, days, in_year(y)),
      weekend_gap = "How weekends have recovered compared with weekdays",
      rush_gap = "How rush hours have recovered compared with off-peak",
      # the ridership views
      sprintf("%s %s %s", view_phrase(), if (who == "station") "at each station" else "in each neighborhood",
        in_year(y)))
  }

  # -- Map -----------------------------------------------------------------------------------------
  scale_now <- reactive({
    m <- meas()
    map_scale(m, if (m == "ridership") nt_vals()$v else c(st_vals()$v, nt_vals()$v), center())
  })
  output$map_legend <- renderUI(bar_legend(scale_now(), map_legend_title(meas())))
  output$map <- renderLeaflet({
    # No keyboard handler: it focuses the map on click, which scrolls the page under the pointer.
    leaflet(options = leafletOptions(minZoom = MIN_ZOOM, preferCanvas = TRUE, zoomSnap = 0.25, keyboard = FALSE,
      attributionControl = FALSE)) |>
      # Place names are written by the page, in the hover cards' number face (map tiles carry their
      # words as images in their own font): boroughs at city scale, neighborhoods once zoomed in. At
      # city scale there is no base map, just the neighborhoods, which cover all of the city's land;
      # zoomed in to a neighborhood, Esri's gray base shows the streets around its stations.
      addProviderTiles(providers$Esri.WorldGrayCanvas, group = "base") |>
      groupOptions("base", zoomLevels = ZOOM_IN) |>
      addLabelOnlyMarkers(data = place_labels$borough[name != "Staten Island"], lng = ~lng, lat = ~lat, label = ~name,
        group = "lbl_boro",
                          labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE, direction = "center",
                            textsize = "14px", className = "map-lbl boro")) |>
      addLabelOnlyMarkers(data = place_labels$nta[type == "0"], lng = ~lng, lat = ~lat, label = ~name,
        group = "lbl_nta",
                          labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE, direction = "center",
                            textsize = "12px", className = "map-lbl nta")) |>
      addLabelOnlyMarkers(data = place_labels$nta[type != "0"], lng = ~lng, lat = ~lat, label = ~name,
        group = "lbl_nta",
                          labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE, direction = "center",
                            textsize = "12px", className = "map-lbl open")) |>
      groupOptions("lbl_boro", zoomLevels = ZOOM_OUT) |>
      groupOptions("lbl_nta", zoomLevels = ZOOM_IN) |>
      fitBounds(CITY_BOX[["west"]], CITY_BOX[["south"]], CITY_BOX[["east"]], CITY_BOX[["north"]],
        options = list(padding = c(6, 2), animate = FALSE)) |>
      add_basemap_credit()
  })
  # Draw, bottom to top in one canvas: neighborhoods shaded by the measure; the subway lines; the
  # zoomed-in neighborhood's outline and its stations.
  observe({
    req(restored())
    sv <- st_vals(); nv <- nt_vals(); f <- focus(); m <- meas(); y <- yr(); day <- eff_day()
    ctr <- center()
    sc <- scale_now()
    proxy <- leafletProxy("map") |> clearGroup("stations") |> clearGroup("ntas") |> clearGroup("subway") |>
      clearGroup("focus")

    g <- merge(nta_shapes, as.data.frame(nv), by.x = "nta_code", by.y = "id", all.x = TRUE)
    g <- merge(g, as.data.frame(NTA_STATIONS), by = "nta_code", all.x = TRUE)
    n_st <- ifelse(is.na(g$N), "no station", sprintf("%d station%s", g$N, ifelse(g$N == 1, "", "s")))
    tr <- tip_rows(m, g, day, y)
    tips <- tip_cards(g$nta_name, htmlEscape(sprintf("%s · %s", g$borough, n_st)), tr$head, tr$lab1, tr$val1, tr$lab2,
      tr$val2,
                      big_for(m, g$v, center = ctr), empty = is.na(g$N))
    op <- if (is.null(f)) 0.9 else ifelse(g$nta_code == f, 0.08, 0.6)
    proxy <- proxy |>
      addPolygons(data = g, layerId = ~nta_code, group = "ntas", fillColor = sc$fill(g$v), fillOpacity = op,
                  color = SURF, weight = 0.8, label = tips, labelOptions = TIP_OPTIONS,
                  highlightOptions = highlightOptions(weight = 2.5, color = INK, bringToFront = FALSE))

    # The subway, faded: every line thin and gray over the shading. A picked station lights its own
    # routes; a picked neighborhood, every route serving its stations. Lit lines are their GTFS colors
    # on a white casing. Drawn here, after the shading and before the stations, so they sit between.
    lit <- if (identical(sel$kind, "station")) station_routes[station_complex_id == sel$id]$route_id
           else if (!is.null(f)) station_routes[station_complex_id %in%
             stations[nta_code == f]$station_complex_id]$route_id
           else character(0)
    proxy <- proxy |> addPolylines(data = subway_lines, group = "subway", color = SUBWAY_GRAY, weight = 1.2,
      opacity = 0.55,
                                   options = pathOptions(interactive = FALSE))
    if (length(lit)) {
      ll <- subway_lines[subway_lines$route_id %in% unique(lit), ]
      proxy <- proxy |>
        addPolylines(data = ll, group = "subway", color = SURF, weight = 6, opacity = 1,
          options = pathOptions(interactive = FALSE)) |>
        addPolylines(data = ll, group = "subway", color = ll$color, weight = 3.5, opacity = 1,
          options = pathOptions(interactive = FALSE))
    }
    if (!is.null(f)) {
      size <- st_summary[day_type == day & time_of_day == "all_day",
        .(station_complex_id, size_base = avg_daily_entries_2019)]
      max_base <- max(size$size_base, na.rm = TRUE)
      d <- merge(stations[nta_code == f, .(station_complex_id, station_complex, daytime_routes, nta_name, lat, lon)],
                 sv, by.x = "station_complex_id", by.y = "id", all.x = TRUE)
      d <- merge(d, size, by = "station_complex_id", all.x = TRUE)[order(-size_base)]  # small circles on top
      proxy <- proxy |>
        addPolygons(data = nta_shapes[nta_shapes$nta_code == f, ], group = "focus", fill = FALSE, color = INK,
          weight = 3,
                    options = pathOptions(interactive = FALSE))
      if (nrow(d)) {
        tr <- tip_rows(m, d, day, y)
        st_tips <- tip_cards(plain_name(d$station_complex),
          paste(bullets_for(d$daytime_routes), htmlEscape(d$nta_name)), tr$head, tr$lab1, tr$val1,
                             tr$lab2, tr$val2, big_for(m, d$v, center = ctr), empty = rep(FALSE, nrow(d)))
        proxy |> addCircleMarkers(data = d, lng = ~lon, lat = ~lat, layerId = ~station_complex_id, group = "stations",
                                  radius = ifelse(is.na(d$size_base), 5, 5 + 15 * sqrt(d$size_base / max_base)),
                                  fillColor = if (m == "ridership") MAP_BLUE5[4] else sc$fill(d$v), fillOpacity = 1,
                                  color = INK, weight = 1.5, label = st_tips, labelOptions = TIP_OPTIONS)
        # a dashed ring round the stations that work disrupted in 2019
        ring <- d[station_complex_id %in% MARKED(mark_day())]
        if (nrow(ring)) proxy |> addCircleMarkers(data = ring, lng = ~lon, lat = ~lat, group = "stations",
          radius = 5 + ifelse(is.na(ring$size_base), 5, 5 + 15 * sqrt(ring$size_base / max_base)),
                                                  fill = FALSE, color = INK, weight = 2, opacity = 1, dashArray = "5,4",
                                                    options = pathOptions(interactive = FALSE))
      }
    }
  })
  # Zoom: fly to the clicked neighborhood, or back out to the city. A view opened from a link jumps
  # straight there instead, since the page is still loading its first tiles.
  first_zoom <- TRUE
  observeEvent(focus(), ignoreNULL = FALSE, {
    req(restored()); f <- focus(); jump <- first_zoom; first_zoom <<- FALSE
    if (is.null(f)) {
      if (!jump) leafletProxy("map") |> flyToBounds(CITY_BOX[["west"]], CITY_BOX[["south"]], CITY_BOX[["east"]],
        CITY_BOX[["north"]], options = list(padding = c(6, 2), duration = 0.6))
    } else {
      bb <- sf::st_bbox(nta_shapes[nta_shapes$nta_code == f, ]); opts <- list(padding = c(40, 40), maxZoom = 15)
      if (jump) leafletProxy("map") |> fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]],
        options = c(opts, animate = FALSE))
      else leafletProxy("map") |> flyToBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]],
        options = c(opts, duration = 0.6))
    }
  })
  output$map_back <- renderUI({
    if (is.null(focus())) return(NULL)
    div(class = "fig-tools", actionButton("map_back_btn", "← All neighborhoods"))
  })
  observeEvent(input$map_back_btn, { focus(NULL); sel$kind <- NULL; sel$id <- NULL })
  observeEvent(input$map_marker_click, { sel$kind <- "station"; sel$id <- input$map_marker_click$id })
  observeEvent(input$map_shape_click, { req(input$map_shape_click$id)
    sel$kind <- "nta"; sel$id <- input$map_shape_click$id; focus(sel$id) })
  # The map's title (on the site, the claim goes here), the measure's definition, and its sources.
  meas_name <- reactive(view_name(meas()))
  # The legend marks the scale's center (the whole subway, or 0), so the definition doesn't repeat it.
  meas_def <- reactive(trimws(paste(MEASURE_DEF[[meas()]],
                                    if (!is_cmp(meas())) TOD_DEF[[tod()]] else "",
                                    if (eff_day() == "all_days" && meas() == "ridership") ALL_DAYS_DEF else "")))
  output$map_ttl <- renderText(heading("neighborhood"))
  output$map_sub <- renderText({   # ridership and earlier years have none
    if (base_of(meas()) != "recovery" || as.integer(yr()) != max(YEARS)) return("")
    MAP_SUB[[if (is_cmp(meas())) meas() else if (eff_day() == "weekday") switch(tod(), all_day = "weekday", tod()) else
      eff_day()]]
  })
  # Above the map, only what its heading doesn't say: which hours are rush hours, and how to read a comparison.
  # What recovery means is said beside the map and above the table.
  # What is measured on the first line, how to read it on the next, so no line breaks mid-sentence.
  output$map_def <- renderUI({ d <- if (meas() == "recovery") TOD_DEF[[tod()]] else meas_def(); i <- regexpr("[.] ", d)
    if (i < 0) d else tagList(span(class = "what", substr(d, 1, i)), " ", substring(d, i + 2)) })


  # -- Side card: the whole subway until a neighborhood or station is picked -----------------------
  output$card_title <- renderUI({
    if (is.null(sel$id)) { y <- as.integer(yr())   # with no place picked, the card is the whole subway's
      return(if (base_of(meas()) == "ridership") sprintf("The whole subway\u2019s ridership %s", in_year(y))
             else sprintf("The whole subway\u2019s ridership %s compared with\u00a02019", in_year(y))) }
    if (sel$kind != "station") return(nta_shapes$nta_name[nta_shapes$nta_code == sel$id])
    s <- stations[station_complex_id == sel$id]
    tagList(plain_name(s$station_complex), " ", span(class = "rb-big", HTML(bullets_for(s$daytime_routes))))
  })
  # words in the text face, figures in the figures' face
  kv <- function(k, v) tags$tr(tags$td(k), tags$td(class = if (grepl("[A-Za-z]{2}", v)) "words" else NULL, v))
  # The measure as one big number, colored by which side of the whole subway it is on.
  big_one <- function(v, whole = TRUE) {
    m <- meas(); b <- big_for(m, v, center = if (whole) NA else center())
    tagList(div(class = "side-big", div(class = "big-col", style = sprintf("color:%s", b$col),
      div(class = "num", b$num), if (nzchar(b$lab)) div(class = "lab", b$lab))),
            div(class = "side-when", when_line()))
  }
  vs_row <- function() if (meas() != "ridership") kv("Whole subway", big_for(meas(), sys_vals()$v)$num)
  # The two numbers behind the big one: 2019 against the year, or the comparison's two halves.
  parts_rows <- function(x) {
    m <- meas()
    if (!is_cmp(m)) {   # one row for each: the period, then 2019
      y <- as.integer(yr())
      return(tagList(kv(sprintf("Average %s %s", DAY_WORD[[eff_day()]], in_year(y)), fmt_n(x$now)),
                     kv("In 2019", fmt_n(x$base))))
    }
    p <- MEASURE_PARTS[[m]]   # one row for each half: "Recovery, off-peak  84%", then "Recovery, rush hours  74%"
    tagList(kv(sprintf("%s, %s", part_head(p), tolower(p$a_lab)), fmt_part(p, x$part_a)),
            kv(sprintf("%s, %s", part_head(p), tolower(p$b_lab)), fmt_part(p, x$part_b)))
  }
  output$map_card <- renderUI({
    m <- meas()
    if (is.null(sel$id)) {
      sv <- sys_vals()
      part <- function(t) fmt_pct(sys_year[year == as.integer(yr()) & day_type == "weekday" &
        time_of_day == t]$recovery)
      return(tagList(
        if (base_of(m) != "ridership") div(class = "fig-def", RECOVERY_SHORT),
        big_one(sv$v),
        tags$table(class = "table plain-table",
          # the two weekday figures the time-of-day table under them doesn't have; not on views about weekends or
          # one rush hour
          if (m == "recovery" && eff_day() != "weekend" && tod() == "all_day") tagList(kv("Weekday rush hours",
            part("rush")), kv("The rest of the weekday", part("off_peak"))),
          parts_rows(sv)),
        card_note("Click a neighborhood to zoom in to its stations.")))
    }
    if (sel$kind == "station") {
      s <- stations[station_complex_id == sel$id]; v <- st_vals()[id == sel$id]
      ms <- st_summary[station_complex_id == sel$id & day_type == eff_day() & time_of_day == tod()]
      mk <- st_mark[station_complex_id == sel$id & !(mark_day() == "weekday" & weekend_only)]
      off <- st_shut[station_complex_id == sel$id & day_type == mark_day()][order(-year)]
      # A note that says the station itself was closed gives those dates already, so its 2019 closing isn't listed
      # again.
      noted <- nrow(st_mark[station_complex_id == sel$id & short == "closed"]) > 0
      lc <- closures[station_complex_id == sel$id & !(noted & year(first_closed_day) <= 2019 &
        year(last_closed_day) >= 2019)][order(first_closed_day)]
      tagList(
        div(class = "side-sub", sprintf("%s, %s", s$nta_name, s$borough)),
        if (nrow(mk)) div(style = DISRUPTED_NOTE, mk$note),
        if (nrow(v)) big_one(v$v, whole = FALSE) else div(class = "side-when", "No figure for this year."),
        tags$table(class = "table plain-table",
          if (nrow(v)) tagList(vs_row(), parts_rows(v)),
          if (m == "recovery" && nrow(ms) && !is.na(ms$months_observed)) kv("Behind the whole subway",
            sprintf("%s of %s months since April 2020", ms$months_behind, ms$months_observed)),
          if (nrow(lc)) kv("Long closures", paste(lc$first_closed_day, "to", lc$last_closed_day, collapse = "; ")),
          if (sum(off$shut) > 0) tagList(lapply(seq_len(nrow(off)), function(i)
            kv(paste("Days closed", if (off$year[i] == 2019) "in\u00a02019" else in_year(off$year[i])),
              sprintf("%d of %d", off$shut[i], off$days[i])))),
        ))
    } else {
      v <- nt_vals()[id == sel$id]
      borough <- nta_shapes$borough[nta_shapes$nta_code == sel$id]
      ss <- merge(stations[nta_code == sel$id, .(station_complex_id, station_complex, daytime_routes)], st_vals(),
        by.x = "station_complex_id", by.y = "id", all.x = TRUE)
      ss <- merge(ss, st_summary[day_type == eff_day() & time_of_day == "all_day",
        .(station_complex_id, b19 = avg_daily_entries_2019)],
                  by = "station_complex_id", all.x = TRUE)[order(-b19)]
      sub <- sprintf("%s · %s", borough, if (nrow(ss)) sprintf("%d station%s", nrow(ss), if (nrow(ss) == 1) "" else
        "s") else "no subway station")
      st_table <- if (nrow(ss)) tags$table(class = "table plain-table",
        # breaks between words only
        tags$thead(tags$tr(tags$th("Station"),
          tags$th(class = "text-end", HTML(gsub("(\\S+-\\S+)", '<span class="text-nowrap">\\1</span>',
          htmlEscape(if (is_cmp(m)) MEASURE_PARTS[[m]]$short else names(MEASURES)[MEASURES == m])))))),
        tags$tbody(lapply(seq_len(nrow(ss)), function(i) tags$tr(
          tags$td(plain_name(ss$station_complex[i]), " ", HTML(bullets_for(ss$daytime_routes[i]))),
          tags$td(class = "text-end", fmt_v(ss$v[i]))))))
      hit <- ss[station_complex_id %in% MARKED(mark_day())]
      tagList(div(class = "side-sub", sub),
              if (nrow(hit)) div(style = DISRUPTED_NOTE,
                sprintf("Work disrupted %s in 2019. Click a station to see how.",
                paste(plain_name(hit$station_complex), collapse = ", "))),
              if (nrow(v)) big_one(v$v, whole = FALSE),
              if (nrow(v)) tags$table(class = "table plain-table", vs_row(), parts_rows(v)),
              st_table)
    }
  })
  # The place picked (or the whole subway) by time of day, for the year: weekdays and weekends down the
  # side, the times of day across, like the MTA's Subway Service Guide. Recovery (entries for ridership),
  # shaded against the whole subway at the same time; the cell the map shows is outlined.
  output$card_tod <- renderUI({
    y <- as.integer(yr()); m <- meas(); picked <- !is.null(sel$id)
    cols <- function(x) x[year == y & day_type %in% c("weekday", "weekend"),
      .(day_type, time_of_day, rec = as_shown_pct(recovery), now = as_shown_n(avg_daily_entries))]
    x <- if (!picked) cols(sys_year) else if (sel$kind == "station") cols(st_year[station_complex_id == sel$id]) else
      cols(nta_year[nta_code == sel$id])
    if (!nrow(x)) return(NULL)
    x <- merge(x, sys_year[year == y, .(day_type, time_of_day, sys_rec = as_shown_pct(recovery))],
      by = c("day_type", "time_of_day"))
    show_n <- base_of(m) == "ridership"
    cell <- function(d, t) {
      r <- x[day_type == d & time_of_day == t]
      if (!nrow(r)) return(tags$td(class = "v", "—"))
      fill <- if (picked && !show_n) tod_fill(round(100 * (r$rec - r$sys_rec), 6)) else SURF
      cur <- !is_cmp(m) && d == eff_day() && t == tod()
      tags$td(class = if (cur) "v cur" else "v", style = sprintf("background:%s;color:%s", fill, tod_ink(fill)),
              title = if (picked && !show_n) sprintf("Whole subway: %s", fmt_pct(r$sys_rec)) else NULL,
              if (show_n) fmt_compact(round(r$now)) else fmt_pct(r$rec))
    }
    tagList(
      div(class = "side-h", sprintf("By time of day %s", in_year(y))),
      tags$table(class = "tod-grid",
        tags$thead(tags$tr(tags$th(class = "rowlab"), lapply(seq_len(nrow(TOD_GRID)), function(i)
          tags$th(HTML(gsub(" ", "<br>", TOD_GRID$name[i])),
            span(if (nzchar(TOD_GRID$hours[i])) TOD_GRID$hours[i] else HTML("&nbsp;")))))),
        tags$tbody(lapply(c(weekday = "Weekdays", weekend = "Weekends"), function(lab) {
          d <- if (lab == "Weekdays") "weekday" else "weekend"
          tags$tr(tags$td(class = "rowlab", lab), lapply(TOD_GRID$time_of_day, function(t) cell(d, t)))
        }))),
      if (picked || show_n) div(class = "tod-note",
        if (show_n) "Entries on an average day. Hours are when entries were recorded."
          else tagList("Colors show recovery above or below the whole subway at the same time.",
            span(class = "hover-only", " Hover a cell for the whole subway."))))
  })
  # The place picked (or the whole subway), month by month.
  place_series <- reactive({
    kind <- if (is.null(sel$id)) "system" else sel$kind
    monthly_series(kind, sel$id, meas(), eff_day(), tod())
  })
  sys_series <- reactive(monthly_series("system", NULL, meas(), eff_day(), tod()))
  output$months_title <- renderText({ y <- as.integer(yr())
    if (is_year(y)) sprintf("Month by month in\u00a0%d", y) else "The last\u00a012\u00a0months, month by month" })
  # The side card's two charts: the picked place in one color, the whole subway in gray, 2019 as a dotted
  # line; each series named at its right end instead of in a legend.
  last_val <- function(v) { v <- v[!is.na(v)]; if (length(v)) tail(v, 1) else NA_real_ }
  end_labels <- function(lab, y, col, rng) {
    ok <- !is.na(y); lab <- lab[ok]; y <- y[ok]; col <- col[ok]
    if (!length(y)) return(list())
    # At least 13% of the axis apart, pushed both ways, then kept inside it: plotly leaves out a label past the end.
    o <- order(y); ys <- y[o]; n <- length(ys); g <- 0.13 * diff(rng)
    if (g > 0 && n > 1) {
      for (k in 1:200) for (i in 2:n) {
        short <- g - (ys[i] - ys[i - 1])
        if (short > 0) { ys[i] <- ys[i] + short / 2; ys[i - 1] <- ys[i - 1] - short / 2 }
      }
      ends <- rng + c(1, -1) * 0.03 * diff(rng)
      ys <- pmin(ys, ends[2] - g * ((n - 1):0)); ys <- pmax(ys, ends[1] + g * (0:(n - 1)))
    }
    y[o] <- ys
    lapply(seq_along(y), function(i) list(x = 1, xref = "paper", xanchor = "left", xshift = 4, y = y[i], yref = "y",
      yanchor = "middle",
                                          text = lab[i], showarrow = FALSE, font = list(size = 12, color = col[i])))
  }
  ref_line <- function(y0) list(type = "line", xref = "paper", x0 = 0, x1 = 1, yref = "y", y0 = y0, y1 = y0,
                                line = list(color = INK, width = 1.5, dash = "dot"))
  # Month initials along the bottom, each year beneath its first month.
  month_axis <- function(y) {
    d <- month_date(YEAR_MONTHS(y)); txt <- substr(format(d, "%b"), 1, 1)
    # a year with one month has no room for its number
    new <- !duplicated(format(d, "%Y")); if (length(d) > 1 && new[2]) new[1] <- FALSE
    txt[new] <- sprintf("%s<br><span style='color:#5c5c5c'>%s</span>", txt[new], format(d[new], "%Y"))
    list(tickmode = "array", tickvals = d, ticktext = txt, tickangle = 0, showgrid = FALSE, ticks = "",
      range = c(min(d) - 18, max(d) + 18))
  }
  this_place <- reactive(if (identical(sel$kind, "station")) "This station" else "This neighborhood")
  output$card_months <- renderPlotly({
    m <- meas(); y <- as.integer(yr()); picked <- !is.null(sel$id)
    x <- place_series()[ym %in% YEAR_MONTHS(y)][, date := month_date(ym)]
    sx <- sys_series()[ym %in% YEAR_MONTHS(y)][, date := month_date(ym)]
    validate(need(any(!is.na(x$v)), "No figure for single months."))
    p <- plot_ly(x, x = ~date); shapes <- list()
    if (m == "ridership") {
      p <- p |> add_bars(y = ~now, marker = list(color = SUBJECT),
        hovertemplate = "%{x|%b}: %{y:,.0f}<extra></extra>") |>
        add_lines(y = ~base, line = list(color = INK, width = 1.5, dash = "dot", shape = "hvh"),
          hovertemplate = "2019 %{x|%b}: %{y:,.0f}<extra></extra>")
      rng <- c(0, 1.12 * max(c(x$now, x$base), na.rm = TRUE)); ytick <- "~s"
      labs <- list(lab = c("2019", if (picked) this_place() else "Whole subway"),
        y = c(last_val(x$base), last_val(x$now)), col = c(INK, SUBJECT))
    } else if (m == "recovery") {
      p <- p |> add_bars(y = ~v, width = 0.7 * 28 * 86400000, marker = list(color = SUBJECT),
        hovertemplate = "%{x|%b}: %{y:.0%}<extra></extra>")
      if (picked) p <- p |>   # each month's whole-subway mark, over a white edge so it shows where it meets a bar
        add_markers(data = sx, x = ~date, y = ~v, marker = list(symbol = "line-ew-open", size = 13, color = SURF,
          line = list(width = 6, color = SURF)), hoverinfo = "skip") |>
        add_markers(data = sx, x = ~date, y = ~v, marker = list(symbol = "line-ew-open", size = 11,
          color = COMPARE_GRAY, line = list(width = 2.5, color = COMPARE_GRAY)),
                    hovertemplate = "Whole subway %{x|%b}: %{y:.0%}<extra></extra>")
      rng <- c(0, max(1.12, 1.08 * max(c(x$v, if (picked) sx$v), na.rm = TRUE))); ytick <- ".0%"
      shapes <- list(ref_line(1))
      labs <- if (picked) list(lab = c("2019", "Whole subway", this_place()), y = c(1, last_val(sx$v), last_val(x$v)),
        col = c(INK, COMPARE_GRAY, SUBJECT))
              else list(lab = c("2019", "Whole subway"), y = c(1, last_val(x$v)), col = c(INK, SUBJECT))
    } else {
      pp <- MEASURE_PARTS[[m]]; ca <- PART_COL[[pp$a_lab]]; cb <- PART_COL[[pp$b_lab]]; rec <- pp$base == "recovery"
      hf <- if (rec) "%{y:.0%}" else "%{y:,.0f}"
      p <- p |> add_lines(y = ~part_a, line = list(color = ca, width = 3),
        hovertemplate = paste0(pp$a_lab, " %{x|%b}: ", hf, "<extra></extra>")) |>
        add_lines(y = ~part_b, line = list(color = cb, width = 3), hovertemplate = paste0(pp$b_lab, " %{x|%b}: ", hf,
          "<extra></extra>"))
      vals <- c(x$part_a, x$part_b)
      if (rec) {   # recovery: the two halves against 2019 (100%)
        rng <- c(min(vals, na.rm = TRUE) - 0.05, max(1.03, max(vals, na.rm = TRUE) + 0.04)); ytick <- ".0%"
        shapes <- list(ref_line(1))
        labs <- list(lab = c("2019", pp$a_lab, pp$b_lab), y = c(1, last_val(x$part_a), last_val(x$part_b)),
          col = c(INK, ca, cb))
      } else {     # ridership: the two halves' entries a day (an hour)
        rng <- c(0, 1.12 * max(vals, na.rm = TRUE)); ytick <- "~s"
        labs <- list(lab = c(pp$a_lab, pp$b_lab), y = c(last_val(x$part_a), last_val(x$part_b)), col = c(ca, cb))
      }
    }
    p |> style_plot(ytick = ytick, hover = "closest") |>
      layout(showlegend = FALSE, shapes = shapes, annotations = end_labels(labs$lab, labs$y, labs$col, rng),
             xaxis = month_axis(y), yaxis = list(range = rng), margin = list(l = 42, r = 118, t = 8, b = 34),
               bargap = 0.3)
  })
  # The band over the year picked in the since-2020 graph (the public map has one year, so no band).
  year_band <- reactive({
    y <- as.integer(yr())
    if (PUBLIC) list() else list(list(type = "rect", xref = "x", yref = "paper", x0 = month_date(YEAR_MONTHS(y)[1]),
      x1 = month_date(YEAR_MONTHS(y)[12]) + 30,
                                      y0 = 0, y1 = 1, fillcolor = "rgba(0,0,0,0.05)", line = list(width = 0)))
  })
  # Recovery since 2020 in each borough, for when nothing is picked: its neighborhoods added up, month by month.
  borough_trend <- function(day, td) {
    b <- nta_mon[day_type == day & time_of_day == td & year >= 2020 & !low_coverage & !is.na(recovery),
                 .(v = as_shown_pct(sum(avg_daily_entries) / sum(baseline_avg_daily_entries))), by = .(borough, ym)][,
                   date := month_date(ym)][order(ym)]
    p <- plot_ly()
    for (n in names(BORO_COL)) {
      d <- b[borough == n]
      p <- p |> add_lines(data = d, x = ~date, y = ~v, line = list(color = BORO_COL[[n]], width = 2),
                          customdata = fmt_pct(d$v), hovertemplate = paste0(n, ": %{customdata}<extra></extra>"))
    }
    # Some lines end within a few points of each other or of 2019 (100%), so the names are spread around them, 9
    # points apart.
    e <- rbind(b[, .(v = last_val(v)), by = .(name = borough)], data.table(name = "2019", v = 1))[order(v,
      name == "2019")]
    at <- e$v
    for (k in 1:200) for (i in seq_along(at)[-1]) {
      short <- 0.09 - (at[i] - at[i - 1])
      if (short > 0) { at[i] <- at[i] + short / 2; at[i - 1] <- at[i - 1] - short / 2 }
    }
    top <- max(1.12, 1.05 * max(b$v, na.rm = TRUE), max(at) + 0.05)
    p |> style_plot(ytick = ".0%") |>
      layout(showlegend = FALSE, shapes = c(year_band(), list(ref_line(1))),
             annotations = end_labels(e$name, at, unname(c(BORO_COL, "2019" = INK)[e$name]), c(0, 0)),
             yaxis = list(range = c(0, top)), margin = list(l = 42, r = 118, t = 5, b = 25))
  }
  output$card_trend <- renderPlotly({
    m <- meas()
    if (is.null(sel$id) && m == "recovery") return(borough_trend(eff_day(), tod()))
    picked <- !is.null(sel$id) && m != "ridership"   # ridership: the place alone (the whole subway is far larger)
    x <- place_series()[year >= 2020][, date := month_date(ym)]
    sx <- sys_series()[year >= 2020][, date := month_date(ym)]
    # Hover figures go in already formatted, as the side card prints them: plotly turns a "+.0f" format
    # into "~+.0f", which d3 rejects, and then shows the raw value (-6.285225%). The box's header carries
    # the month, so each line gives its name and figure.
    shown <- function(v) switch(m, recovery = fmt_pct(v), ridership = fmt_n(v), fmt_gap(v))
    own <- if (is.null(sel$id)) "Whole subway" else this_place()
    p <- plot_ly()
    if (picked) p <- p |> add_lines(data = sx, x = ~date, y = ~v, line = list(color = COMPARE_GRAY, width = 1.5),
                                    customdata = shown(sx$v), hovertemplate = "Whole subway: %{customdata}<extra></extra>")
    p <- p |> add_lines(data = x, x = ~date, y = ~v, line = list(color = SUBJECT, width = 2.5),
                        customdata = shown(x$v), hovertemplate = paste0(own, ": %{customdata}<extra></extra>"))
    rng <- range(c(x$v, if (picked) sx$v, if (m == "recovery") 1), na.rm = TRUE)
    rng <- rng + c(-1, 1) * 0.08 * diff(rng)
    labs <- list(lab = c(if (m == "recovery") "2019", if (picked) "Whole subway", if (picked) this_place() else
      if (is.null(sel$id)) "Whole subway" else NULL),
                 y = c(if (m == "recovery") 1, if (picked) last_val(sx$v),
                   if (picked || is.null(sel$id)) last_val(x$v)),
                 col = c(if (m == "recovery") INK, if (picked) COMPARE_GRAY, if (picked || is.null(sel$id)) SUBJECT))
    p |> style_plot(ytick = switch(m, recovery = ".0%", ridership = "~s", "+.0f")) |>
      layout(showlegend = FALSE, shapes = c(year_band(), if (m == "recovery") list(ref_line(1))),
             annotations = end_labels(labs$lab, labs$y, labs$col, rng),
             yaxis = list(range = rng, ticksuffix = if (m %in% names(MEASURE_PARTS)) "%" else ""),
             margin = list(l = 42, r = 118, t = 5, b = 25))
  })
  # -- Every station or neighborhood ---------------------------------------------------------------
  output$tbl_title <- renderText(heading(if (identical(input$tbl_level, "nta")) "neighborhood" else "station"))
  output$tbl_def <- renderText(meas_def())
  tbl_data <- reactive({
    lvl <- req(input$tbl_level); m <- meas(); sv <- sys_vals()
    v <- if (lvl == "station") st_vals() else nt_vals()
    d <- if (lvl == "station") {
      merge(stations[, .(id = station_complex_id, Station = plain_name(station_complex), Lines = daytime_routes,
        Borough = borough, Neighborhood = nta_name)], v, by = "id")
    } else merge(NTA_WITH_STATIONS[, .(id = nta_code, Neighborhood = nta_name, Borough = borough)], v, by = "id")
    if (nzchar(input$tbl_borough)) d <- d[Borough == input$tbl_borough]
    keys <- intersect(c("Station", "Lines", "Neighborhood", "Borough"), names(d))
    out <- switch(m,
      recovery = d[, c(.SD[, keys, with = FALSE], list(`2019 avg day` = base, `Avg day` = now, Recovery = rec,
        `Vs. whole subway (%)` = round(100 * (rec - sv$v), 6)))],
      ridership = d[, c(.SD[, keys, with = FALSE], list(`Avg day` = now, `2019 avg day` = base,
        `Change a day` = now - base, Recovery = rec))],
      {
        p <- MEASURE_PARTS[[m]]
        if (p$base == "recovery") d[, c(.SD[, keys, with = FALSE], setNames(list(part_a, part_b, v, round(v - sv$v, 6)),
          c(part_cols(p), "Difference (%)", "Vs. whole subway (%)")))]
        else d[, c(.SD[, keys, with = FALSE], setNames(list(part_a, part_b, v), c(part_cols(p), "Difference (%)")))]
      })
    if (lvl == "station")   # what work did to the station in 2019, and on how many of the view's days ("" = nothing)
      out[, `Disrupted in 2019` :=
        fcoalesce(fifelse(d$id %in% MARKED(mark_day()),
        st_mark[[paste0("days_", mark_day())]][match(d$id, st_mark$station_complex_id)], ""), "")]
    out
  })
  output$tbl <- renderReactable({
    d <- tbl_data(); m <- meas()
    # The difference is set in the map's two end colors: red below the whole subway, blue above it.
    # A phone hides the column in the comparisons, heading and figures both ("far").
    side <- function(value) paste("fig", if (is_cmp(m)) "far",
      if (is.na(value) || round(value, DIFF_DIGITS) == 0) "" else if (value < 0) "below" else "above")
    noun <- if (identical(input$tbl_level, "nta")) "neighborhoods" else "stations"
    extra <- "Disrupted in 2019" %in% names(d)   # the station table has one column more
    pct <- colFormat(percent = TRUE, digits = 0); num <- colFormat(separators = TRUE, digits = 0)
    cols <- list(`2019 avg day` = colDef(format = num, class = "fig far", headerClass = "far"),
      `Avg day` = colDef(format = num, class = paste("fig", if (m == "recovery") "far"),
      headerClass = if (m == "recovery") "far"), `Change a day` = colDef(format = num, class = "fig far",
      headerClass = "far"),
                 Recovery = colDef(format = pct, class = "fig", minWidth = 80),
                   Weekdays = colDef(format = pct, class = "fig", minWidth = 74),
                   Weekends = colDef(format = pct, class = "fig", minWidth = 74),
                 `Off-peak` = colDef(format = pct, class = "fig"), `Rush hours` = colDef(format = pct, class = "fig"),
                 `Weekdays (a day)` = colDef(format = num, class = "fig"), `Weekends (a day)` = colDef(format = num,
                   class = "fig"),
                 `Off-peak (an hour)` = colDef(format = num, class = "fig"),
                   `Rush hours (an hour)` = colDef(format = num, class = "fig"),
                 `Difference (%)` = colDef(format = colFormat(digits = DIFF_DIGITS, suffix = "%"), class = "fig",
                   minWidth = 84),
                 `Vs. whole subway (%)` = colDef(format = colFormat(digits = DIFF_DIGITS, suffix = "%"), class = side,
                   headerClass = if (is_cmp(m)) "far", minWidth = if (extra) 78 else 104),
                 # The station's route bullets ride in its name's cell; Lines stays a column of its own in the CSV.
                 Station = colDef(minWidth = if (extra) 137 else 153, html = TRUE,
                   cell = function(value, index) paste(htmlEscape(value), bullets_for(d$Lines[index]))),
                 Neighborhood = colDef(minWidth = if (extra) 104 else 137, class = if (noun == "stations") "far",
                   headerClass = if (noun == "stations") "far"),
                 Borough = colDef(minWidth = if (extra) 68 else 59, class = paste("far", if (noun == "stations") "mid"),
                   headerClass = paste("far", if (noun == "stations") "mid")), Lines = colDef(show = FALSE),
                 # The count stays on one line with its unit: "Next stop closed / 159 days".
                 `Disrupted in 2019` = colDef(class = "far", headerClass = "far", minWidth = 117, cell = function(value)
                   gsub("([0-9]+) (days?|weekdays?)", "\\1\u00a0\\2",
                     gsub("([0-9]+) weekend (days?)", "\\1\u00a0weekend\u00a0\\2", value))))
    sort_col <- switch(m, recovery = "Recovery", ridership = "Avg day", "Difference (%)")
    # Columns share the width in proportion to these minimums, which are small enough that every column fits
    # down to the phone layout.
    reactable(d, columns = cols[intersect(names(cols), names(d))],
      defaultColDef = colDef(minWidth = 65, sortNALast = TRUE), searchable = TRUE, compact = TRUE, highlight = TRUE,
              defaultPageSize = 12, defaultSorted = setNames(list(if (m == "ridership") "desc" else "asc"), sort_col),
              language = reactableLang(pageInfo = paste("{rowStart}–{rowEnd} of {rows}", noun)), theme = TABLE_THEME)
  })
  output$tbl_download <- downloadHandler(
    # The name says everything the view does: "station_recovery_weekends_last-12-months.csv".
    filename = function() {
      when <- if (!is.null(cmp())) c(weekend_gap = "weekends vs weekdays",
        rush_gap = "weekday rush vs off-peak")[[cmp()]]
              else if (tod() == "all_day") DAY_LABEL[[eff_day()]] else paste("weekday",
                names(TOD_CHOICES)[TOD_CHOICES == tod()])
      parts <- c(if (identical(input$tbl_level, "nta")) "neighborhood" else "station", base_meas(), when,
                 year_label(as.integer(yr())), if (nzchar(input$tbl_borough)) input$tbl_borough)
      paste0(paste(gsub("[^a-z0-9]+", "-", tolower(parts)), collapse = "_"), ".csv")
    },
    # Every percentage in the file is out of 100 and says (%) in its column's name.
    content = function(f) {
      d <- copy(tbl_data())
      shares <- intersect(c("Recovery", "Weekdays", "Weekends", "Off-peak", "Rush hours"), names(d))
      for (k in shares) set(d, j = k, value = 100 * d[[k]])
      setnames(d, shares, sprintf("%s (%%)", shares))
      for (k in grep("(%)", names(d), fixed = TRUE, value = TRUE)) set(d, j = k, value = round(d[[k]], 2))
      fwrite(d, f)
    })

}

shinyApp(ui, server)
