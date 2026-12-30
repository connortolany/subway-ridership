# 04_download_reference.R
# Downloads the small reference datasets the map checks against or joins to: the MTA's official daily and
# monthly ridership and its station monthly ridership (for the checks), the MTA's station and entrance
# lists, and NYC's 2020 Neighborhood Tabulation Areas (NTAs). Each is saved as-is in
# ridership/data/raw/reference/, with the date it was pulled in pulled_at.csv; the MTA datasets'
# methodology PDFs go to ridership/source_docs/. Every run downloads every file again. A download that
# fails leaves the copy already on disk in place, with its old date in pulled_at.csv, and says so; with
# no copy on disk, the run stops.
#
# Usage (from the repository's top folder): Rscript ridership/scripts/04_download_reference.R

suppressPackageStartupMessages({
  library(httr2)
  library(here)
  library(jsonlite)
})

out <- here("ridership", "data", "raw", "reference")
docs <- here("ridership", "source_docs")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
dir.create(docs, recursive = TRUE, showWarnings = FALSE)

old_log <- if (file.exists(file.path(out, "pulled_at.csv"))) read.csv(file.path(out, "pulled_at.csv")) else NULL

# Runs get(tmp), which writes the file to tmp; only if it succeeds does tmp replace the copy on disk.
fetch <- function(file, url, get) {
  tmp <- tempfile()
  err <- tryCatch({ get(tmp); NULL }, error = function(e) conditionMessage(e))
  if (is.null(err)) {
    file.copy(tmp, file.path(out, file), overwrite = TRUE)
    return(data.frame(file = file, url = url, pulled_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
  }
  prev <- old_log[old_log$file == file, ]
  if (!file.exists(file.path(out, file)) || nrow(prev) != 1) stop("Couldn't download ", file, " and there's no copy on disk: ", err)
  message("FAILED ", file, ": ", err, "\n  Kept the copy pulled ", prev$pulled_at)
  prev
}
save_url <- function(url, file) {
  fetch(file, url, function(tmp) request(url) |> req_timeout(600) |> req_retry(max_tries = 3) |> req_perform(path = tmp))
}


log <- rbind(
  # MTA Daily Ridership and Traffic: Beginning 2020 (long format: date, mode, count)
  save_url("https://data.ny.gov/resource/sayj-mze2.csv?$limit=1000000&$order=date,mode",
           "mta_daily_ridership.csv"),
  # MTA Daily Ridership Data: 2020 - 2025 (deprecated predecessor, ends Jan 2025). Kept
  # because it publishes "% of comparable pre-pandemic day", the MTA's own 2019 comparison.
  save_url("https://data.ny.gov/resource/vxuj-8kew.csv?$limit=1000000&$order=date",
           "mta_daily_ridership_2020_2025.csv"),
  # MTA Subway Stations: one row per station (GTFS stop), with its complex ID
  save_url("https://data.ny.gov/resource/39hk-dx4f.csv?$limit=10000", "mta_subway_stations.csv"),
  # MTA Subway Entrances and Exits: 2024: one row per entrance, with its complex ID
  save_url("https://data.ny.gov/resource/i9wp-a4ja.csv?$limit=10000", "mta_subway_entrances.csv"),
  # MTA Subway Stations and Complexes: one row per complex (used only to cross-check)
  save_url("https://data.ny.gov/resource/5f5g-n3cz.csv?$limit=10000", "mta_stations_complexes.csv"),
  # 2020 Neighborhood Tabulation Areas (NYC Department of City Planning, via NYC Open Data)
  save_url("https://data.cityofnewyork.us/resource/9nt8-h7nd.geojson?$limit=10000", "nta2020.geojson"),
  # MTA Monthly Ridership / Traffic Data: Beginning January 2008. Official monthly totals from
  # the MTA's operating budget (revenue actuals); covers 2018-2019, so it checks the baseline too.
  save_url("https://data.ny.gov/resource/xfre-bxip.csv?$limit=100000&$order=month,agency",
           "mta_monthly_ridership.csv"),
  # MTA Subway Station Monthly Ridership: Beginning February 2017. Built from the same fare
  # transactions as the hourly data, so a consistency check, not an independent one.
  save_url("https://data.ny.gov/resource/ak4z-sape.csv?$select=month,station_complex_id,ridership,transfers&$limit=1000000&$order=month,station_complex_id",
           "mta_station_monthly_ridership.csv")
)
write.csv(log, file.path(out, "pulled_at.csv"), row.names = FALSE)

# Methodology attachments of the MTA ridership datasets used as references
for (id in c("sayj-mze2", "vxuj-8kew", "xfre-bxip", "ak4z-sape")) {
  att <- fromJSON(sprintf("https://data.ny.gov/api/views/%s.json", id))$metadata$attachments
  for (i in seq_len(nrow(att))) {
    dest <- file.path(docs, paste0(id, "_", att$filename[i]))
    if (!file.exists(dest)) {
      request(sprintf("https://data.ny.gov/api/views/%s/files/%s?download=true&filename=%s",
                      id, att$assetId[i], att$filename[i])) |>
        req_perform(path = dest)
    }
  }
}
print(log)
