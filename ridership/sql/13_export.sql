-- 13_export.sql
-- Writes the finished tables to ridership/data/final/ as Parquet, one file per table.
-- scripts/10_recovery.R writes the recovery tables.
-- Run from the repository's top folder:  duckdb ridership/data/ridership.duckdb < ridership/sql/13_export.sql

COPY (SELECT * FROM calendar ORDER BY day)
  TO 'ridership/data/final/calendar.parquet' (FORMAT parquet);
COPY (SELECT * FROM station_complex ORDER BY station_complex_id)
  TO 'ridership/data/final/station_complex.parquet' (FORMAT parquet);
COPY (SELECT station_complex_id, transit_mode, day, ym, day_type, source, entries, transfers,
             share AS share_of_system, level_vs_usual, status
      FROM station_day_status ORDER BY station_complex_id, day)
  TO 'ridership/data/final/station_day.parquet' (FORMAT parquet);
COPY (SELECT * FROM closure_run ORDER BY station_complex_id, first_closed_day)
  TO 'ridership/data/final/closure_run.parquet' (FORMAT parquet);
COPY (SELECT * FROM day_coverage ORDER BY day)
  TO 'ridership/data/final/day_coverage.parquet' (FORMAT parquet);
COPY (SELECT * FROM validation_daily ORDER BY day)
  TO 'ridership/data/final/validation_daily.parquet' (FORMAT parquet);
COPY (SELECT * FROM validation_time_of_day ORDER BY ym)
  TO 'ridership/data/final/validation_time_of_day.parquet' (FORMAT parquet);
COPY (SELECT * FROM validation_monthly ORDER BY ym)
  TO 'ridership/data/final/validation_monthly.parquet' (FORMAT parquet);
COPY (SELECT * FROM validation_official_monthly ORDER BY ym)
  TO 'ridership/data/final/validation_official_monthly.parquet' (FORMAT parquet);
COPY (SELECT * FROM validation_payment_fit)
  TO 'ridership/data/final/validation_payment_fit.parquet' (FORMAT parquet);
COPY (SELECT * FROM validation_official_recovery ORDER BY ym)
  TO 'ridership/data/final/validation_official_recovery.parquet' (FORMAT parquet);
COPY (SELECT * FROM baseline_check ORDER BY mta_day_type, month)
  TO 'ridership/data/final/baseline_check.parquet' (FORMAT parquet);
COPY (SELECT * FROM recovery_check ORDER BY ym)
  TO 'ridership/data/final/recovery_check.parquet' (FORMAT parquet);
COPY (SELECT * FROM holiday_list_check ORDER BY variant, month)
  TO 'ridership/data/final/holiday_list_check.parquet' (FORMAT parquet);
COPY (SELECT * FROM incomplete_day ORDER BY day)
  TO 'ridership/data/final/incomplete_day.parquet' (FORMAT parquet);
COPY (SELECT * FROM mode_fix ORDER BY station_complex_id, day)
  TO 'ridership/data/final/mode_fix.parquet' (FORMAT parquet);
