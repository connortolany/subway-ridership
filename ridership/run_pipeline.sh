#!/bin/sh
# The ridership map's data pipeline, every step in order. Run from the repository's top folder:
#   sh ridership/run_pipeline.sh [--refresh-from=2026-11]
# 03 skips months already on disk. The MTA keeps adding riders to recent months, so a refresh gives the last month on
# disk as --refresh-from, which downloads it again. 04 downloads every reference file again (a failed download keeps the
# copy on disk). The DuckDB steps rebuild every table.
set -e
DB=ridership/data/ridership.duckdb
mkdir -p ridership/data/final ridership/notes/method_checks

Rscript ridership/scripts/03_download_ridership.R "$@"
Rscript ridership/scripts/04_download_reference.R

for step in 05_load 06_coverage 07_validate 08_stations_nta 13_export; do
  echo "== $step"
  duckdb "$DB" < "ridership/sql/$step.sql"
done
# Subway lines and each station's routes, for the map. Reads data/shared/gtfs/ (routes,
# trips and shapes from the MTA's static GTFS).
Rscript ridership/scripts/17_subway_lines.R
# The recovery numbers: riders in the last 12 months over 2019, counts only. Then the same numbers by separate code, and both against the MTA's figures.
Rscript ridership/scripts/10_recovery.R
Rscript ridership/scripts/checks/counts_only.R
Rscript ridership/scripts/checks/recovery_vs_mta.R
