-- 06_coverage.sql
-- What the hourly data covers, day by day and station by station, and which station-days are
-- closures rather than ridership. Builds station_day_status, which every later step reads.
-- Run from the repository's top folder:  duckdb ridership/data/ridership.duckdb < ridership/sql/06_coverage.sql

-- A station-day counts as closed when its share of systemwide entries is below this fraction of
-- the station's usual share. The value sits in the trough of the full distribution: nearly all
-- closed days are under 2%, and very few station-days fall near 10%.
SET VARIABLE closed_below = 0.10;
-- A day counts as incomplete when the hourly series falls this far below the MTA's official daily
-- count, relative to its usual offset from it over the surrounding four weeks. The value sits in an empty stretch of the distribution.
SET VARIABLE incomplete_below = -0.025;

CREATE OR REPLACE TABLE data_span AS
SELECT min(day) AS first_day, max(day) AS last_day,
       -- latest complete month: the last month whose final day is in the data
       strftime(CASE WHEN max(day) = last_day(max(day)) THEN max(day)
                     ELSE date_trunc('month', max(day)) - INTERVAL 1 DAY END, '%Y-%m') AS latest_complete_month
FROM station_day;

-- 1. Systemwide coverage per day (subway): hours with entries, complexes reporting per hour,
--    and the day's total.
CREATE OR REPLACE TABLE day_coverage AS
SELECT c.day, c.dow, c.day_type, c.holiday, c.source,
       coalesce(h.hours_with_entries, 0) AS hours_with_entries,
       h.min_stations_in_hour, h.max_stations_in_hour,
       coalesce(s.n_stations, 0) AS n_stations, s.entries
FROM calendar c
LEFT JOIN (SELECT day, count(*) AS hours_with_entries, min(n_stations) AS min_stations_in_hour,
                  max(n_stations) AS max_stations_in_hour
           FROM system_hour WHERE transit_mode = 'subway' GROUP BY day) h USING (day)
LEFT JOIN (SELECT day, count(*) AS n_stations, sum(entries)::BIGINT AS entries
           FROM station_day WHERE transit_mode = 'subway' GROUP BY day) s USING (day)
WHERE c.day BETWEEN (SELECT first_day FROM data_span) AND (SELECT last_day FROM data_span);

-- Official daily subway counts (MTA Daily Ridership and Traffic: Beginning 2020), from 2020-03-01.
CREATE OR REPLACE TABLE official_daily AS
SELECT date::DATE AS day,
       sum(count::DOUBLE) FILTER (WHERE mode = 'Subway')::BIGINT AS official_subway,
       sum(count::DOUBLE) FILTER (WHERE mode = 'SIR')::BIGINT    AS official_sir
FROM read_csv('ridership/data/raw/reference/mta_daily_ridership.csv', all_varchar = true)
GROUP BY 1;

-- Incomplete days: the hourly series normally sits within about 1% of the official next-day count, at
-- an offset that drifts slowly (07_validate.sql). A day far below its usual offset is missing entries: on the days this
-- finds, OMNY taps fall short of their usual share of MetroCard swipes while all hours and stations
-- are present. These days are left out of every average (see station_day_status).
CREATE OR REPLACE TABLE incomplete_day AS
WITH d AS (
  SELECT c.day, c.entries AS hourly_subway, o.official_subway, c.entries / o.official_subway - 1 AS diff
  FROM day_coverage c JOIN official_daily o USING (day)),
r AS (
  SELECT *, median(diff) OVER (ORDER BY day RANGE BETWEEN INTERVAL 14 DAY PRECEDING
                                                  AND INTERVAL 14 DAY FOLLOWING) AS usual_diff
  FROM d)
SELECT day, hourly_subway, official_subway, diff, usual_diff, diff - usual_diff AS drop_vs_usual
FROM r WHERE diff - usual_diff < getvariable('incomplete_below');

ALTER TABLE day_coverage ADD COLUMN incomplete BOOLEAN;
UPDATE day_coverage SET incomplete = day IN (SELECT day FROM incomplete_day);

-- 2. Hours where far fewer complexes than usual recorded entries: the number reporting is compared
--    with the median for the same hour of day, day type and month.
CREATE OR REPLACE TABLE hour_coverage AS
WITH h AS (
  SELECT s.hour, s.day, hour(s.hour) AS hod, c.ym, c.day_type, s.n_stations, s.entries
  FROM system_hour s JOIN calendar c USING (day) WHERE s.transit_mode = 'subway')
SELECT *, median(n_stations) OVER (PARTITION BY ym, day_type, hod) AS usual_stations,
       median(entries) OVER (PARTITION BY ym, day_type, hod) AS usual_entries
FROM h;

-- 3. Station-days. Every complex x every calendar day of the data span, with its entries (0 when it
--    has no row), its share of systemwide subway entries, and that share relative to the complex's
--    usual share (median over all its days of the same kind: weekdays, or weekends and holidays).
CREATE OR REPLACE TABLE station_life AS
SELECT station_complex_id, transit_mode, min(day) AS first_day, max(day) AS last_day
FROM station_day GROUP BY ALL;

CREATE OR REPLACE TABLE station_day_status AS
WITH grid AS (
  SELECT l.station_complex_id, l.transit_mode, c.day, c.ym, c.year, c.month, c.day_type, c.source
  FROM station_life l JOIN calendar c
    ON c.day BETWEEN (SELECT first_day FROM data_span) AND (SELECT last_day FROM data_span)),
sys AS (SELECT day, entries AS system_entries FROM day_coverage),
j AS (
  SELECT g.*, coalesce(s.entries, 0) AS entries, coalesce(s.transfers, 0) AS transfers,
         s.entries IS NULL AS no_row, coalesce(s.entries, 0) / y.system_entries AS share
  FROM grid g
  LEFT JOIN station_day s USING (station_complex_id, transit_mode, day)
  LEFT JOIN sys y USING (day)),
usual AS (
  SELECT station_complex_id, transit_mode, day_type = 'weekday' AS is_weekday, median(share) AS usual_share
  FROM j WHERE NOT no_row GROUP BY ALL)
SELECT j.station_complex_id, j.transit_mode, j.day, j.ym, j.year, j.month, j.day_type, j.source,
       j.entries, j.transfers, j.share, j.share / u.usual_share AS level_vs_usual,
       CASE WHEN j.day IN (SELECT day FROM incomplete_day) THEN 'excluded: incomplete day'
            WHEN j.no_row THEN 'closed: no entries'
            WHEN j.share / u.usual_share < getvariable('closed_below') THEN 'closed: residual entries'
            ELSE 'open' END AS status
FROM j JOIN usual u ON u.station_complex_id = j.station_complex_id AND u.transit_mode = j.transit_mode
                   AND u.is_weekday = (j.day_type = 'weekday');

-- 4. Closure runs: consecutive closed days at one complex. Runs of 28+ days are "long closures"
--    (flagged in the station tables, never dropped).
CREATE OR REPLACE TABLE closure_run AS
WITH s AS (
  SELECT station_complex_id, transit_mode, day, status LIKE 'closed%' AS closed,
         row_number() OVER (PARTITION BY station_complex_id, transit_mode ORDER BY day)
       - row_number() OVER (PARTITION BY station_complex_id, transit_mode, status LIKE 'closed%' ORDER BY day) AS grp
  FROM station_day_status WHERE status <> 'excluded: incomplete day')
SELECT station_complex_id, transit_mode, min(day) AS first_closed_day, max(day) AS last_closed_day,
       count(*) AS days_closed, count(*) >= 28 AS long_closure
FROM s WHERE closed GROUP BY station_complex_id, transit_mode, grp;

-- Results for the run log
SELECT * FROM data_span;
SELECT day, round(100 * diff, 2) AS diff_pct, round(100 * usual_diff, 2) AS usual_diff_pct FROM incomplete_day;
SELECT source, count(*) AS days, sum((n_stations = 0)::INT) AS days_without_data,
       sum((hours_with_entries < 23)::INT) AS days_with_under_23_hours,
       min(n_stations) AS fewest_complexes_in_a_day
FROM day_coverage GROUP BY source ORDER BY source;
SELECT status, count(*) AS station_days, sum(entries) AS entries FROM station_day_status
WHERE transit_mode = 'subway' GROUP BY status ORDER BY status;
