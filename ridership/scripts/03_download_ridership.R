# 03_download_ridership.R
# Pulls the three MTA Subway Hourly Ridership datasets from data.ny.gov,
# aggregated on the server: the SoQL queries in ridership/sql/soql/ run once per
# calendar month, and only their results come down. Each result is saved as
# ridership/data/raw/hourly/<query>/YYYY-MM.csv; months already on disk are
# skipped, so a rerun only fetches what is missing. Recent weeks get revised
# for late transactions, so --refresh-from=YYYY-MM re-pulls that month onward.
#
#   t69i-h2me  MTA Subway Hourly Ridership: 2017-2019
#   wujg-7c2s  MTA Subway Hourly Ridership: 2020-2024
#   5wq4-mkjj  MTA Subway Hourly Ridership: Beginning 2025
#
# Usage (from the repository's top folder):
#   Rscript ridership/scripts/03_download_ridership.R [--refresh-from=2026-10] [--only=system_hour]
# About 4 x 120 requests of 40 s to 2 min each, 4 at a time: 2-3 hours from empty. station_day_period
# returns ~65,000 rows a month, so it pages (two requests a month).

suppressPackageStartupMessages({
  library(httr2)
  library(here)
  library(purrr)
  library(readr)
  library(jsonlite)
})

out_root <- here("ridership", "data", "raw", "hourly")
soql_dir <- here("ridership", "sql", "soql")
queries  <- c("station_day", "system_hour", "system_day_fare", "station_day_period", "station_day_payment")
page     <- 50000L

args <- commandArgs(TRUE)
refresh_from <- sub("^--refresh-from=", "", grep("^--refresh-from=", args, value = TRUE))
# --only=station_day,system_hour limits the run to some queries (to split the work between two runs)
only <- unlist(strsplit(sub("^--only=", "", grep("^--only=", args, value = TRUE)), ","))
if (length(only)) queries <- intersect(queries, only)

datasets <- data.frame(
  id    = c("t69i-h2me", "wujg-7c2s", "5wq4-mkjj"),
  first = as.Date(c("2017-01-13", "2020-01-01", "2025-01-01")),
  last  = as.Date(c("2019-12-31", "2024-12-31", NA))
)

soql_url <- function(id) sprintf("https://data.ny.gov/resource/%s.csv", id)

# The newest dataset's last day changes daily: ask the server.
latest <- fromJSON(sprintf(
  "https://data.ny.gov/resource/5wq4-mkjj.json?$query=%s",
  URLencode("SELECT max(transit_timestamp) AS last_hour", reserved = TRUE)))$last_hour
datasets$last[3] <- as.Date(substr(latest, 1, 10))
message("Newest hour in the Beginning 2025 dataset: ", latest)

# Read a .soql file, drop its comment lines, and fill in the placeholders.
read_soql <- function(name) {
  lines <- readLines(file.path(soql_dir, paste0(name, ".soql")))
  paste(lines[!grepl("^\\s*--", lines)], collapse = " ")
}
fill <- function(q, start, end, offset) {
  q <- gsub("{start}", format(start), q, fixed = TRUE)
  q <- gsub("{end}", format(end), q, fixed = TRUE)
  gsub("{offset}", offset, q, fixed = TRUE)
}

# One task per query x month. Each month sits inside exactly one dataset,
# because the dataset boundaries fall on year ends.
months <- seq(as.Date("2017-01-01"), as.Date(format(datasets$last[3], "%Y-%m-01")), by = "month")
tasks <- do.call(rbind, lapply(months, function(m) {
  d <- datasets[m >= as.Date(format(datasets$first, "%Y-%m-01")) & m <= datasets$last, ][1, ]
  end <- seq(m, by = "month", length.out = 2)[2]
  data.frame(month = format(m, "%Y-%m"), id = d$id,
             start = max(m, d$first), end = min(end, d$last + 1))
}))
tasks <- merge(tasks, data.frame(query = queries))
tasks$path <- file.path(out_root, tasks$query, paste0(tasks$month, ".csv"))
for (q in queries) dir.create(file.path(out_root, q), recursive = TRUE, showWarnings = FALSE)

if (length(refresh_from)) {
  redo <- tasks$month >= refresh_from & file.exists(tasks$path)
  file.remove(tasks$path[redo])
  message("Re-pulling ", sum(redo), " files from ", refresh_from, " on")
}
todo <- tasks[!file.exists(tasks$path), ]
message(nrow(todo), " of ", nrow(tasks), " query-months to pull")

make_req <- function(t, offset = 0L) {
  request(soql_url(t$id)) |>
    req_url_query(`$query` = fill(read_soql(t$query), t$start, t$end, offset)) |>
    req_timeout(900) |>
    req_retry(max_tries = 4, backoff = function(i) 30 * i)
}

# Fetch one task, paging if a month ever returns a full page.
fetch_all <- function(t, first_resp) {
  body <- resp_body_string(first_resp)
  out <- read_csv(I(body), col_types = cols(.default = "c"), progress = FALSE)
  offset <- page
  while (nrow(out) %% page == 0 && nrow(out) > 0) {
    more <- read_csv(I(resp_body_string(req_perform(make_req(t, offset)))),
                     col_types = cols(.default = "c"), progress = FALSE)
    if (!nrow(more)) break
    out <- rbind(out, more)
    offset <- offset + page
  }
  out
}

log_path <- file.path(out_root, "pull_log.csv")
batches <- split(seq_len(nrow(todo)), ceiling(seq_len(nrow(todo)) / 8))
for (b in batches) {
  b <- b[!file.exists(todo$path[b])]   # another run may have fetched some meanwhile
  if (!length(b)) next
  resps <- req_perform_parallel(lapply(b, function(i) make_req(todo[i, ])),
                                max_active = 4, on_error = "continue", progress = FALSE)
  for (k in seq_along(b)) {
    t <- todo[b[k], ]
    r <- resps[[k]]
    if (inherits(r, "error")) {
      message("FAILED ", t$query, " ", t$month, ": ", conditionMessage(r))
      next
    }
    x <- fetch_all(t, r)
    tmp <- paste0(t$path, ".part")
    write_csv(x, tmp, na = "")
    file.rename(tmp, t$path)
    write_csv(data.frame(query = t$query, month = t$month, dataset = t$id,
                         start = t$start, end = t$end, rows = nrow(x),
                         pulled_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
              log_path, append = file.exists(log_path))
    message(t$query, " ", t$month, ": ", nrow(x), " rows")
  }
}
missing <- tasks$path[!file.exists(tasks$path)]
if (length(missing)) {
  message(length(missing), " files still missing; rerun the script to retry them.")
} else message("All ", nrow(tasks), " query-months on disk.")
