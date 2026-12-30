# Subway ridership recovery

The code behind the map at https://connortolany.github.io/ridership/, in R and SQL (DuckDB).

## Files

Everything is in `ridership/`, and `run_pipeline.sh` runs it in order.

| File | What it does |
| --- | --- |
| `scripts/03_download_ridership.R`, `sql/soql/` | Downloads the MTA's hourly ridership from data.ny.gov, added up by station, day and time of day |
| `scripts/04_download_reference.R` | Downloads the station, entrance and neighborhood lists, and the MTA's official totals |
| `sql/05_load.sql` | Loads the downloads and builds the calendar |
| `sql/06_coverage.sql` | Finds the days each station was closed |
| `sql/07_validate.sql` | Compares the hourly counts with the MTA's official totals |
| `sql/08_stations_nta.sql` | Places each station in a neighborhood |
| `sql/13_export.sql` | Writes the finished tables |
| `scripts/10_recovery.R` | Calculates recovery for every station, neighborhood and time of day |
| `scripts/17_subway_lines.R` | Builds the subway lines on the map |
| `scripts/checks/` | Calculates recovery a second time with separate code, and compares it with the MTA's published figures |
| `workbench/` | The map, a Shiny app |
| `reference/` | Tables from the MTA's website, and the notes on stations with work in 2019 |

## Running it

It needs R, the [DuckDB command line](https://duckdb.org/docs/installation/), and these R packages: arrow, bslib, data.table, DBI, duckdb, here, htmltools, httr2, jsonlite, leaflet, plotly, purrr, reactable, readr, sf, shiny.

1. Download the MTA's [subway schedule files](https://rrgtfsfeeds.s3.amazonaws.com/gtfs_subway.zip) and unzip `routes.txt`, `trips.txt` and `shapes.txt` into `data/shared/gtfs/`.
2. From this folder, run `sh ridership/run_pipeline.sh`. The first download takes 2 to 3 hours.
3. Open the map: `Rscript -e 'shiny::runApp("ridership/workbench", launch.browser = TRUE)'`

## Data

- MTA Subway Hourly Ridership: [2017-2019](https://data.ny.gov/d/t69i-h2me), [2020-2024](https://data.ny.gov/d/wujg-7c2s), [beginning 2025](https://data.ny.gov/d/5wq4-mkjj)
- MTA subway tables: [2019](https://www.mta.info/document/16136), [2025](https://www.mta.info/document/213556)
- MTA [monthly](https://data.ny.gov/d/xfre-bxip) and [daily](https://data.ny.gov/d/sayj-mze2) ridership totals, for the checks
- MTA [stations](https://data.ny.gov/d/39hk-dx4f), [entrances](https://data.ny.gov/d/i9wp-a4ja) and [schedule files](https://rrgtfsfeeds.s3.amazonaws.com/gtfs_subway.zip)
- NYC Planning [2020 neighborhoods](https://data.cityofnewyork.us/d/9nt8-h7nd)
