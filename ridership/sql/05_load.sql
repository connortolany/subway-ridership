-- 05_load.sql
-- Loads the server-side aggregates from 03_download_ridership.R into typed tables and builds the
-- calendar of day types. Nothing is cleaned here; later steps flag and fix.
-- Run from the repository's top folder:  duckdb ridership/data/ridership.duckdb < ridership/sql/05_load.sql

-- Which of the three hourly datasets a date comes from (their boundaries fall on year ends).
CREATE OR REPLACE MACRO source_dataset(d) AS
  CASE WHEN d < DATE '2020-01-01' THEN 'hourly 2017-2019'
       WHEN d < DATE '2025-01-01' THEN 'hourly 2020-2024'
       ELSE 'hourly beginning 2025' END;

-- Entries per station complex x day x mode, as pulled. A complex can carry two names on one day
-- around a rename, which the pull returns as two rows; they are summed here.
CREATE OR REPLACE TABLE station_day_as_pulled AS
SELECT station_complex_id,
       transit_mode,
       day::DATE                                   AS day,
       sum(entries::DOUBLE)::BIGINT                AS entries,
       sum(transfers::DOUBLE)::BIGINT              AS transfers,
       sum(n_rows::INT)::INT                       AS n_rows,
       string_agg(DISTINCT station_complex, ' | ') AS name_that_day,
       any_value(borough)                          AS borough
FROM read_csv('ridership/data/raw/hourly/station_day/*.csv', all_varchar = true)
GROUP BY ALL;

-- Mode is a property of the complex: each complex takes the mode it carries on most days. Rows
-- labeled with another mode (e.g. one day at Tompkinsville, a Staten Island Railway station,
-- labeled subway) are relabeled; they are listed in mode_fix.
CREATE OR REPLACE TABLE complex_mode AS
SELECT station_complex_id, arg_max(transit_mode, n_days) AS transit_mode, count(*) AS modes_seen
FROM (SELECT station_complex_id, transit_mode, count(*) AS n_days FROM station_day_as_pulled GROUP BY ALL)
GROUP BY station_complex_id;

CREATE OR REPLACE TABLE mode_fix AS
SELECT p.station_complex_id, p.day, p.transit_mode AS mode_as_pulled, m.transit_mode AS mode_used, p.entries
FROM station_day_as_pulled p JOIN complex_mode m USING (station_complex_id)
WHERE p.transit_mode <> m.transit_mode;

CREATE OR REPLACE TABLE station_day AS
SELECT p.station_complex_id, m.transit_mode, p.day, source_dataset(p.day) AS source,
       sum(p.entries)::BIGINT AS entries, sum(p.transfers)::BIGINT AS transfers, sum(p.n_rows)::INT AS n_rows,
       string_agg(DISTINCT p.name_that_day, ' | ') AS name_that_day, any_value(p.borough) AS borough
FROM station_day_as_pulled p JOIN complex_mode m USING (station_complex_id)
GROUP BY p.station_complex_id, m.transit_mode, p.day;

-- Entries per station complex x day x time of day (station_day_period.soql): the hour the entries
-- were recorded in, grouped into overnight 0-6, AM peak 6-10, midday 10-16, PM peak 16-20 and
-- evening 20-24. Mode as in station_day (the complex's own mode). A complex with no entries in a
-- period has no row for it.
CREATE OR REPLACE TABLE station_day_period AS
SELECT p.station_complex_id, m.transit_mode, p.day::DATE AS day, p.period,
       sum(p.entries::DOUBLE)::BIGINT AS entries, sum(p.n_rows::INT)::INT AS n_rows
FROM read_csv('ridership/data/raw/hourly/station_day_period/*.csv', all_varchar = true) p
JOIN complex_mode m USING (station_complex_id)
GROUP BY ALL;

-- Entries per station complex x day x payment method (station_day_payment.soql): MetroCard or OMNY.
-- Used only in the checks: how far each payment method runs from the official totals.
CREATE OR REPLACE TABLE station_day_payment AS
SELECT p.station_complex_id, m.transit_mode, p.day::DATE AS day, p.payment_method,
       sum(p.entries::DOUBLE)::BIGINT AS entries, sum(p.n_rows::INT)::INT AS n_rows
FROM read_csv('ridership/data/raw/hourly/station_day_payment/*.csv', all_varchar = true) p
JOIN complex_mode m USING (station_complex_id)
GROUP BY ALL;

-- Systemwide entries per hour x mode, and how many complexes recorded entries that hour.
CREATE OR REPLACE TABLE system_hour AS
SELECT hour::TIMESTAMP AS hour, hour::DATE AS day, transit_mode,
       entries::DOUBLE::BIGINT AS entries, transfers::DOUBLE::BIGINT AS transfers,
       n_stations::INT AS n_stations
FROM read_csv('ridership/data/raw/hourly/system_hour/*.csv', all_varchar = true);

-- Systemwide entries per day x mode x payment method x fare class.
CREATE OR REPLACE TABLE system_day_fare AS
SELECT day::DATE AS day, transit_mode, payment_method, fare_class_category,
       entries::DOUBLE::BIGINT AS entries, transfers::DOUBLE::BIGINT AS transfers
FROM read_csv('ridership/data/raw/hourly/system_day_fare/*.csv', all_varchar = true);

-- Calendar ------------------------------------------------------------------------------------
-- Federal holidays (5 U.S.C. 6103): the date itself and, when it falls on a weekend, the weekday
-- it is observed on (Saturday -> Friday before, Sunday -> Monday after). Juneteenth from 2021.
CREATE OR REPLACE MACRO nth_dow(y, m, t, n) AS   -- nth weekday t (1 = Monday) of month m
  make_date(y, m, 1) + ((t - isodow(make_date(y, m, 1)) + 7) % 7 + 7 * (n - 1))::INT;
CREATE OR REPLACE MACRO observed(d) AS
  CASE isodow(d) WHEN 6 THEN d - 1 WHEN 7 THEN d + 1 ELSE d END;

CREATE OR REPLACE TABLE federal_holiday AS
WITH y AS (SELECT unnest(range(2016, 2028)) AS y),
h AS (
  SELECT y, 'New Year''s Day' AS holiday, make_date(y, 1, 1) AS actual FROM y UNION ALL
  SELECT y, 'Martin Luther King Jr. Day', nth_dow(y, 1, 1, 3) FROM y UNION ALL
  SELECT y, 'Washington''s Birthday', nth_dow(y, 2, 1, 3) FROM y UNION ALL
  SELECT y, 'Memorial Day', make_date(y, 5, 31) - ((isodow(make_date(y, 5, 31)) - 1) % 7)::INT FROM y UNION ALL
  SELECT y, 'Juneteenth', make_date(y, 6, 19) FROM y WHERE y >= 2021 UNION ALL
  SELECT y, 'Independence Day', make_date(y, 7, 4) FROM y UNION ALL
  SELECT y, 'Labor Day', nth_dow(y, 9, 1, 1) FROM y UNION ALL
  SELECT y, 'Columbus Day', nth_dow(y, 10, 1, 2) FROM y UNION ALL
  SELECT y, 'Veterans Day', make_date(y, 11, 11) FROM y UNION ALL
  SELECT y, 'Thanksgiving Day', nth_dow(y, 11, 4, 4) FROM y UNION ALL
  SELECT y, 'Christmas Day', make_date(y, 12, 25) FROM y)
SELECT holiday, actual, observed(actual) AS observed FROM h;

-- day_type: 'weekday' = Monday-Friday that is not a federal holiday (actual or observed date);
-- 'weekend' = Saturday or Sunday that is not a federal holiday's actual date; 'holiday' = the rest.
-- 10_recovery.R leaves out only the seven holidays the MTA does (mta_holidays.R), not every one here.
CREATE OR REPLACE TABLE calendar AS
WITH d AS (SELECT unnest(generate_series(DATE '2017-01-01', DATE '2026-12-31', INTERVAL 1 DAY))::DATE AS day)
SELECT d.day,
       year(d.day)                               AS year,
       month(d.day)                              AS month,
       strftime(d.day, '%Y-%m')                  AS ym,
       isodow(d.day)                             AS isodow,
       dayname(d.day)                            AS dow,
       h.holiday,
       CASE WHEN h.holiday IS NOT NULL THEN 'holiday'
            WHEN isodow(d.day) IN (6, 7) THEN 'weekend'
            ELSE 'weekday' END                   AS day_type,
       source_dataset(d.day)                     AS source
FROM d
LEFT JOIN (SELECT actual AS day, holiday FROM federal_holiday
           UNION SELECT observed, holiday || ' (observed)' FROM federal_holiday WHERE observed <> actual) h
  USING (day);

-- Loaded rows, for the run log
SELECT * FROM mode_fix;
SELECT 'station_day' AS tbl, count(*) AS n_rows, min(day) AS first_day, max(day) AS last_day FROM station_day
UNION ALL SELECT 'system_hour', count(*), min(day), max(day) FROM system_hour
UNION ALL SELECT 'system_day_fare', count(*), min(day), max(day) FROM system_day_fare;
