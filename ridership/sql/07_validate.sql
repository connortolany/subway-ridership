-- 07_validate.sql
-- Checks the combined hourly series against the MTA's official ridership:
--   1. daily and monthly totals against "MTA Daily Ridership and Traffic: Beginning 2020" (sayj-mze2),
--      the next-day counts, from March 2020;
--   1b. monthly totals against "MTA Monthly Ridership / Traffic Data: Beginning January 2008" (xfre-bxip),
--      the official monthly figures from the MTA's operating budget (fare revenue), from January 2018;
--      and against "MTA Subway Station Monthly Ridership" (ak4z-sape), built from the same fare
--      transactions as the hourly data (a consistency check, not an independent one);
--   2. what explains the difference, by payment method and fare class;
--   3. the 2019 baseline, the MTA's holiday list, and the systemwide recovery against the MTA's own "% of comparable
--      pre-pandemic day" in "MTA Daily Ridership Data: 2020 - 2025" (vxuj-8kew), which compares
--      each day with the 2019 average for the same day type (non-holiday weekday, Saturday,
--      Sunday/holiday) in the same month.
-- Run from the repository's top folder:  duckdb ridership/data/ridership.duckdb < ridership/sql/07_validate.sql

-- Official daily figures (official_daily is loaded in 06_coverage.sql) -----------------------------
CREATE OR REPLACE TABLE official_daily_2020_2025 AS
SELECT date::DATE AS day,
       subways_total_estimated_ridership::DOUBLE::BIGINT             AS subway,
       subways_of_comparable_pre_pandemic_day::DOUBLE                AS subway_share_of_2019,
       staten_island_railway_total_estimated_ridership::DOUBLE::BIGINT AS sir,
       staten_island_railway_of_comparable_pre_pandemic_day::DOUBLE  AS sir_share_of_2019
FROM read_csv('ridership/data/raw/reference/mta_daily_ridership_2020_2025.csv', all_varchar = true);

-- The hourly series, summed to days by mode (every station row, before any closure rule).
CREATE OR REPLACE TABLE hourly_daily AS
SELECT day,
       sum(entries) FILTER (WHERE transit_mode = 'subway')::BIGINT        AS subway,
       coalesce(sum(entries) FILTER (WHERE transit_mode = 'staten_island_railway'), 0)::BIGINT AS sir,
       coalesce(sum(entries) FILTER (WHERE transit_mode = 'tram'), 0)::BIGINT AS tram
FROM station_day GROUP BY day;

-- 1. Daily and monthly comparison ------------------------------------------------------------------
CREATE OR REPLACE TABLE validation_daily AS
SELECT c.day, c.ym, c.dow, c.day_type, c.holiday, c.source,
       h.subway, h.sir, h.tram, o.official_subway, o.official_sir,
       p.subway AS official_2020_2025_subway, p.subway_share_of_2019,
       dc.incomplete                                AS incomplete_day,
       h.subway / o.official_subway - 1             AS diff_subway,
       (h.subway + h.sir) / o.official_subway - 1   AS diff_subway_plus_sir,
       h.sir / nullif(o.official_sir, 0) - 1        AS diff_sir
FROM calendar c
JOIN hourly_daily h USING (day)
JOIN official_daily o USING (day)
LEFT JOIN day_coverage dc USING (day)
LEFT JOIN official_daily_2020_2025 p USING (day);

CREATE OR REPLACE TABLE validation_monthly AS
SELECT ym, any_value(source) AS source, count(*) AS days,
       sum(subway)::BIGINT AS hourly_subway, sum(official_subway)::BIGINT AS official_subway,
       sum(subway) / sum(official_subway) - 1               AS diff_subway,
       sum(subway + sir) / sum(official_subway) - 1         AS diff_subway_plus_sir,
       sum(sir) / nullif(sum(official_sir), 0) - 1          AS diff_sir,
       max(abs(diff_subway))                                AS worst_day_abs_diff_subway
FROM validation_daily GROUP BY ym ORDER BY ym;

-- 1b. Official monthly totals (fare revenue) and the MTA's station monthly dataset ----------------------
CREATE OR REPLACE TABLE official_monthly AS
SELECT strftime(month::TIMESTAMP, '%Y-%m') AS ym,
       sum(ridership::DOUBLE) FILTER (WHERE agency = 'Subway') AS official_monthly_subway,
       sum(ridership::DOUBLE) FILTER (WHERE agency = 'SIR')    AS official_monthly_sir
FROM read_csv('ridership/data/raw/reference/mta_monthly_ridership.csv', all_varchar = true)
GROUP BY 1;

-- One row per month from January 2018: the hourly series (all subway station rows, every day), its
-- MetroCard and OMNY parts, the official monthly total, the next-day counts summed (complete months
-- only), and the MTA's station monthly dataset summed.
CREATE OR REPLACE TABLE validation_official_monthly AS
WITH h AS (
  SELECT strftime(day, '%Y-%m') AS ym, count(*) AS days, sum(subway) AS hourly_subway
  FROM hourly_daily GROUP BY 1),
pay AS (
  SELECT strftime(day, '%Y-%m') AS ym,
         sum(entries) FILTER (WHERE payment_method = 'metrocard')              AS hourly_metrocard,
         coalesce(sum(entries) FILTER (WHERE payment_method = 'omny'), 0)      AS hourly_omny
  FROM system_day_fare WHERE transit_mode = 'subway' GROUP BY 1),
nd AS (
  SELECT strftime(day, '%Y-%m') AS ym, count(*) AS days, sum(official_subway) AS nextday_subway
  FROM official_daily WHERE official_subway IS NOT NULL GROUP BY 1),
sm AS (
  SELECT strftime(month::TIMESTAMP, '%Y-%m') AS ym, sum(ridership::DOUBLE) AS station_monthly_subway
  FROM read_csv('ridership/data/raw/reference/mta_station_monthly_ridership.csv', all_varchar = true) GROUP BY 1),
cal AS (SELECT ym, count(*) AS days_in_month FROM calendar GROUP BY 1)
SELECT h.ym, h.days, cal.days_in_month, h.hourly_subway, pay.hourly_metrocard, pay.hourly_omny,
       pay.hourly_omny / (pay.hourly_metrocard + pay.hourly_omny)       AS omny_share,
       o.official_monthly_subway,
       CASE WHEN nd.days = cal.days_in_month THEN nd.nextday_subway END AS nextday_subway,
       sm.station_monthly_subway,
       h.hourly_subway / o.official_monthly_subway - 1                  AS hourly_vs_official_monthly,
       CASE WHEN nd.days = cal.days_in_month THEN nd.nextday_subway / o.official_monthly_subway - 1 END AS nextday_vs_official_monthly,
       sm.station_monthly_subway / h.hourly_subway - 1                  AS station_monthly_vs_hourly
FROM h JOIN official_monthly o USING (ym) JOIN cal USING (ym)
LEFT JOIN pay USING (ym) LEFT JOIN nd USING (ym) LEFT JOIN sm USING (ym)
WHERE h.days = cal.days_in_month AND o.official_monthly_subway IS NOT NULL
ORDER BY h.ym;

-- Which payment method the difference sits in: official monthly total = a x hourly MetroCard + b x hourly
-- OMNY, least squares through the origin over the months in each span. a or b = 1 means that method's
-- entries in the hourly data add up to what the official total counts for them.
CREATE OR REPLACE MACRO fit_a(mc, om, r) AS
  (sum(om*om)*sum(mc*r) - sum(mc*om)*sum(om*r)) / (sum(mc*mc)*sum(om*om) - sum(mc*om)^2);
CREATE OR REPLACE MACRO fit_b(mc, om, r) AS
  (sum(mc*mc)*sum(om*r) - sum(mc*om)*sum(mc*r)) / (sum(mc*mc)*sum(om*om) - sum(mc*om)^2);
CREATE OR REPLACE TABLE validation_payment_fit AS
WITH x AS (SELECT ym, hourly_metrocard AS mc, hourly_omny AS om, official_monthly_subway AS r FROM validation_official_monthly)
SELECT 'every month' AS span, count(*) AS months, fit_a(mc, om, r) AS metrocard_factor, fit_b(mc, om, r) AS omny_factor FROM x
UNION ALL
SELECT 'from 2023', count(*), fit_a(mc, om, r), fit_b(mc, om, r) FROM x WHERE ym >= '2023-01'
UNION ALL
-- With OMNY taken as matching (factor 1), the MetroCard factor each span needs; 2018-2019 is all MetroCard.
SELECT 'MetroCard only, OMNY taken as matching: ' || span, count(*), sum(r - om) / sum(mc), 1
FROM (SELECT *, CASE WHEN ym < '2020-01' THEN '2018-2019' WHEN ym < '2023-01' THEN '2020-2022'
                     WHEN ym < '2025-01' THEN '2023-2024' ELSE '2025-2026' END AS span FROM x)
GROUP BY span
ORDER BY 1;

-- Whole-subway recovery (every day, each month against the same month of 2019) from the hourly series
-- and from the official monthly totals: how far the hourly data's recovery sits from the official one.
CREATE OR REPLACE TABLE validation_official_recovery AS
WITH v AS (SELECT ym, right(ym, 2) AS mm, hourly_subway, official_monthly_subway FROM validation_official_monthly)
SELECT v.ym, v.hourly_subway / b.hourly_subway AS hourly_recovery,
       v.official_monthly_subway / b.official_monthly_subway AS official_recovery,
       100 * (v.hourly_subway / b.hourly_subway - v.official_monthly_subway / b.official_monthly_subway) AS diff_pp
FROM v JOIN v b ON b.mm = v.mm AND left(b.ym, 4) = '2019'
WHERE v.ym >= '2020-01'
ORDER BY v.ym;

-- 2. What the difference is made of: the day's gap (hourly minus official, subway) next to each
--    payment method x fare class's entries that day.
CREATE OR REPLACE TABLE validation_fare_daily AS
SELECT v.day, v.ym, v.subway - v.official_subway AS gap, f.payment_method, f.fare_class_category,
       f.entries, f.transfers
FROM validation_daily v
JOIN system_day_fare f ON f.day = v.day AND f.transit_mode = 'subway';

-- 3. The 2019 baseline and recovery against the MTA's own comparison ---------------------------------
-- The MTA's day types: non-holiday weekday, Saturday, Sunday or holiday (federal holidays here).
CREATE OR REPLACE MACRO mta_day_type(day_type, isodow) AS
  CASE WHEN day_type = 'weekday' THEN 'weekday' WHEN isodow = 6 AND day_type = 'weekend' THEN 'saturday'
       ELSE 'sunday_holiday' END;

-- 2019 average daily subway entries per month x MTA day type, from the hourly 2017-2019 dataset.
CREATE OR REPLACE TABLE hourly_2019_baseline AS
SELECT c.month, mta_day_type(c.day_type, c.isodow) AS mta_day_type, count(*) AS days,
       avg(h.subway) AS hourly_avg_2019
FROM hourly_daily h JOIN calendar c USING (day)
WHERE c.year = 2019 GROUP BY ALL;

-- Implied MTA baseline for each day = official count / published share of 2019. The share is
-- rounded to 2 decimals, so each day's implied baseline carries up to +/-0.5 points / share of error;
-- the median over a month's days is used.
CREATE OR REPLACE TABLE baseline_check AS
WITH implied AS (
  SELECT c.month, mta_day_type(c.day_type, c.isodow) AS mta_day_type, c.year,
         p.subway / p.subway_share_of_2019 AS implied_baseline
  FROM official_daily_2020_2025 p JOIN calendar c ON c.day = p.day
  WHERE p.subway_share_of_2019 >= 0.3 AND c.holiday IS NULL)  -- rounding error is large below 0.3
SELECT *, hourly_avg_2019 / mta_implied_baseline_2019 - 1 AS diff
FROM (SELECT i.month, i.mta_day_type, count(*) AS days_used,
             median(i.implied_baseline) AS mta_implied_baseline_2019,
             any_value(b.hourly_avg_2019) AS hourly_avg_2019
      FROM implied i JOIN hourly_2019_baseline b USING (month, mta_day_type)
      GROUP BY i.month, i.mta_day_type)
ORDER BY mta_day_type, month;

-- Which holiday list the MTA used: the 2019 weekday average recomputed with some federal holidays
-- counted as ordinary weekdays, against the MTA's implied 2019 weekday baseline.
CREATE OR REPLACE TABLE holiday_list_check AS
WITH variants AS (
  SELECT * FROM (VALUES
    ('all federal holidays out (used)', []::VARCHAR[]),
    ('MLK, Columbus and Veterans Day as weekdays', ['Martin Luther King Jr. Day', 'Columbus Day', 'Veterans Day']),
    ('those three and Presidents'' Day as weekdays',
     ['Martin Luther King Jr. Day', 'Columbus Day', 'Veterans Day', 'Washington''s Birthday'])) t(variant, as_weekday)),
cal AS (
  SELECT v.variant, c.day, c.month,
         CASE WHEN c.day_type = 'holiday' AND c.isodow <= 5
                   AND list_contains(v.as_weekday, replace(c.holiday, ' (observed)', '')) THEN 'weekday'
              ELSE c.day_type END AS day_type
  FROM calendar c, variants v WHERE c.year = 2019),
ours AS (
  SELECT variant, month, avg(h.subway) AS hourly_avg_2019
  FROM cal JOIN hourly_daily h USING (day) WHERE day_type = 'weekday' GROUP BY ALL)
SELECT o.variant, o.month, o.hourly_avg_2019, b.mta_implied_baseline_2019,
       o.hourly_avg_2019 / b.mta_implied_baseline_2019 - 1 AS diff
FROM ours o JOIN baseline_check b ON b.month = o.month AND b.mta_day_type = 'weekday'
ORDER BY o.variant, o.month;

-- Systemwide recovery per month and MTA day type (09's measure, recomputed here), against the average
-- of the MTA's published daily shares over the same days. Federal holidays and incomplete days (06)
-- are left out of both.
CREATE OR REPLACE TABLE recovery_check AS
WITH days AS (
  SELECT c.day, c.ym, c.month, mta_day_type(c.day_type, c.isodow) AS mta_day_type
  FROM calendar c WHERE c.holiday IS NULL AND c.day NOT IN (SELECT day FROM incomplete_day)),
ours AS (
  SELECT d.ym, d.month, d.mta_day_type, avg(h.subway) AS avg_subway
  FROM days d JOIN hourly_daily h USING (day) GROUP BY ALL),
base AS (
  SELECT d.month, d.mta_day_type, avg(h.subway) AS avg_2019
  FROM days d JOIN hourly_daily h USING (day) WHERE year(d.day) = 2019 GROUP BY ALL),
mta AS (
  SELECT d.ym, d.mta_day_type, avg(p.subway_share_of_2019) AS mta_share, count(*) AS days
  FROM official_daily_2020_2025 p JOIN days d USING (day) GROUP BY ALL)
SELECT m.ym, m.mta_day_type, m.days, o.avg_subway / b.avg_2019 AS our_recovery, m.mta_share AS mta_recovery,
       100 * (o.avg_subway / b.avg_2019 - m.mta_share) AS diff_pp
FROM mta m JOIN ours o USING (ym, mta_day_type) JOIN base b ON b.month = o.month AND b.mta_day_type = o.mta_day_type
ORDER BY m.mta_day_type, m.ym;

-- Time of day (station_day_period.soql) ------------------------------------------------------------
-- Two checks per month. (1) Each station-day's five periods should add up to its whole-day total from
-- the separate station_day pull. (2) The periods summed over all subway complexes should match the
-- systemwide hourly pull (system_hour.soql) with its hours grouped into the same periods; that pull
-- groups by timestamp, not by the period expression, so it checks the grouping itself. Both pulls
-- come from the same datasets, so a difference can also be a revision between the pull dates
-- (late transactions are added to recent weeks).
CREATE OR REPLACE TABLE validation_time_of_day AS
WITH st AS (
  SELECT d.day, d.entries AS day_total, p.period_total
  FROM station_day d
  JOIN (SELECT station_complex_id, transit_mode, day, sum(entries) AS period_total
        FROM station_day_period GROUP BY ALL) p USING (station_complex_id, transit_mode, day)),
st_m AS (
  SELECT strftime(day, '%Y-%m') AS ym, count(*) AS station_days,
         count(*) FILTER (WHERE day_total = period_total) AS station_days_equal,
         sum(day_total) AS day_total, sum(period_total) AS period_total
  FROM st GROUP BY ALL),
per AS (
  SELECT day, period, sum(entries) AS entries FROM station_day_period WHERE transit_mode = 'subway' GROUP BY ALL),
hr AS (
  SELECT day, CASE WHEN hour(hour) < 6 THEN 'overnight' WHEN hour(hour) < 10 THEN 'am_peak'
                   WHEN hour(hour) < 16 THEN 'midday' WHEN hour(hour) < 20 THEN 'pm_peak' ELSE 'evening' END AS period,
         sum(entries) AS entries
  FROM system_hour WHERE transit_mode = 'subway' AND day IN (SELECT DISTINCT day FROM per) GROUP BY ALL),
sys_m AS (
  SELECT strftime(coalesce(p.day, h.day), '%Y-%m') AS ym,
         count(*) AS day_periods, count(*) FILTER (WHERE p.entries = h.entries) AS day_periods_equal,
         sum(p.entries) AS period_entries, sum(h.entries) AS hourly_entries
  FROM per p FULL JOIN hr h USING (day, period) GROUP BY ALL)
SELECT s.ym, s.station_days, s.station_days_equal, s.day_total, s.period_total,
       s.period_total / s.day_total - 1 AS station_diff,
       y.day_periods, y.day_periods_equal, y.period_entries, y.hourly_entries,
       y.period_entries / y.hourly_entries - 1 AS system_diff
FROM st_m s FULL JOIN sys_m y USING (ym)
ORDER BY ym;

-- The payment-method pull (station_day_payment.soql) against the station_day pull: each station-day's
-- MetroCard and OMNY entries should add up to its total. Late transactions added between the two pulls
-- show as small differences in recent weeks.
CREATE OR REPLACE TABLE validation_payment_pull AS
WITH p AS (SELECT station_complex_id, transit_mode, day, sum(entries) AS payment_total FROM station_day_payment GROUP BY ALL)
SELECT strftime(d.day, '%Y-%m') AS ym, count(*) AS station_days,
       count(p.day) AS station_days_with_payment, count(*) FILTER (WHERE p.payment_total = d.entries) AS station_days_equal,
       sum(d.entries) AS day_total, sum(p.payment_total) AS payment_total, sum(p.payment_total) / sum(d.entries) - 1 AS diff
FROM station_day d LEFT JOIN p USING (station_complex_id, transit_mode, day)
GROUP BY 1 ORDER BY 1;

-- Results for the run log
SELECT count(*) AS months, sum(station_days) AS station_days, sum(station_days_with_payment) AS with_payment,
       sum(station_days_equal) AS equal, round(100 * max(abs(diff)), 4) AS max_month_diff_pct
FROM validation_payment_pull;
SELECT left(ym, 4) AS year, count(*) AS months,
       round(100 * median(hourly_vs_official_monthly), 2) AS hourly_vs_official_monthly_pct,
       round(100 * median(nextday_vs_official_monthly), 2) AS nextday_vs_official_monthly_pct,
       round(100 * median(station_monthly_vs_hourly), 2) AS station_monthly_vs_hourly_pct,
       round(100 * median(omny_share), 1) AS omny_share_pct
FROM validation_official_monthly GROUP BY 1 ORDER BY 1;
SELECT span, months, round(metrocard_factor, 4) AS metrocard_factor, round(omny_factor, 4) AS omny_factor FROM validation_payment_fit;
SELECT count(*) AS station_months_checked FROM read_csv('ridership/data/raw/reference/mta_station_monthly_ridership.csv', all_varchar = true);
SELECT count(*) AS months, sum(station_days) AS station_days, sum(station_days_equal) AS station_days_equal,
       round(100 * max(abs(station_diff)), 4) AS max_station_diff_pct,
       sum(day_periods) AS system_day_periods, sum(day_periods_equal) AS system_day_periods_equal,
       round(100 * max(abs(system_diff)), 4) AS max_system_diff_pct
FROM validation_time_of_day;
SELECT source, count(*) AS months, round(100 * median(diff_subway), 2) AS median_diff_pct,
       round(100 * min(diff_subway), 2) AS min_diff_pct, round(100 * max(diff_subway), 2) AS max_diff_pct,
       round(100 * median(diff_subway_plus_sir), 2) AS median_diff_with_sir_pct
FROM validation_monthly WHERE days >= 28 GROUP BY source ORDER BY source;
SELECT mta_day_type, round(100 * median(diff), 2) AS median_diff_pct, round(100 * min(diff), 2) AS min_pct,
       round(100 * max(diff), 2) AS max_pct FROM baseline_check GROUP BY ALL;
SELECT variant, round(100 * median(abs(diff)), 2) AS median_abs_diff_pct, round(100 * max(abs(diff)), 2) AS max_abs_diff_pct
FROM holiday_list_check GROUP BY variant ORDER BY 2;
SELECT mta_day_type, round(median(diff_pp), 2) AS median_diff_pp, round(min(diff_pp), 2) AS min_pp,
       round(max(diff_pp), 2) AS max_pp FROM recovery_check WHERE ym >= '2020-04' GROUP BY ALL ORDER BY 1;
