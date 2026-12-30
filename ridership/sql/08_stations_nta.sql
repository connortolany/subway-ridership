-- 08_stations_nta.sql
-- Station complex locations from the MTA Subway Stations dataset, the join to the ridership data's
-- station_complex_id, and each complex's 2020 Neighborhood Tabulation Area (NTA).
-- Geometry work is in EPSG:2263 (NY State Plane, Long Island, feet), the project's projection.
-- Run from the repository's top folder:  duckdb ridership/data/ridership.duckdb < ridership/sql/08_stations_nta.sql
INSTALL spatial;
LOAD spatial;

CREATE OR REPLACE MACRO to_2263(g) AS ST_Transform(g, 'EPSG:4326', 'EPSG:2263', always_xy := true);

-- 2020 NTAs (City Planning). nta_type: 0 residential, 5 Rikers Island, 6 special use,
-- 7 cemetery, 8 airport, 9 park.
CREATE OR REPLACE TABLE nta AS
SELECT nta2020 AS nta_code, ntaname AS nta_name, ntaabbrev AS nta_abbrev, ntatype::INT AS nta_type,
       boroname AS borough, cdta2020 AS cdta_code, cdtaname AS cdta_name,
       to_2263(geom) AS geom_2263
FROM ST_Read('ridership/data/raw/reference/nta2020.geojson');

-- One row per station (GTFS stop) in MTA Subway Stations, with its complex ID.
CREATE OR REPLACE TABLE subway_station AS
SELECT gtfs_stop_id, station_id::INT AS station_id, complex_id AS station_complex_id,
       stop_name, line, division, borough AS borough_code, daytime_routes, structure,
       gtfs_latitude::DOUBLE AS lat, gtfs_longitude::DOUBLE AS lon,
       to_2263(ST_Point(gtfs_longitude::DOUBLE, gtfs_latitude::DOUBLE)) AS geom_2263
FROM read_csv('ridership/data/raw/reference/mta_subway_stations.csv', all_varchar = true);

-- Each station's NTA (used to flag complexes whose stations sit in more than one NTA).
CREATE OR REPLACE TABLE subway_station_nta AS
SELECT s.gtfs_stop_id, s.station_complex_id, n.nta_code
FROM subway_station s LEFT JOIN nta n ON ST_Within(s.geom_2263, n.geom_2263);

-- Complex location = the centroid of its stations' GTFS points.
CREATE OR REPLACE TABLE complex_point AS
SELECT station_complex_id,
       count(*)                                     AS n_stations,
       string_agg(stop_name, ' / ' ORDER BY station_id) AS stop_names,
       -- Ordered, so a complex's route bullets keep one order from run to run (unordered until 2026-12-21).
       string_agg(DISTINCT daytime_routes, ' ' ORDER BY daytime_routes) AS daytime_routes,
       any_value(borough_code)                      AS borough_code,
       ST_Point(avg(ST_X(geom_2263)), avg(ST_Y(geom_2263))) AS geom_2263
FROM subway_station GROUP BY station_complex_id;

-- How far apart a complex's stations are (largest distance from the complex point), in metres.
CREATE OR REPLACE TABLE complex_spread AS
SELECT c.station_complex_id, max(ST_Distance(c.geom_2263, s.geom_2263)) * 0.3048 AS max_station_offset_m,
       count(DISTINCT sn.nta_code) AS n_station_ntas,
       string_agg(DISTINCT sn.nta_code, ', ' ORDER BY sn.nta_code) AS station_ntas
FROM complex_point c
JOIN subway_station s USING (station_complex_id)
JOIN subway_station_nta sn USING (gtfs_stop_id)
GROUP BY c.station_complex_id;

-- The NTA each complex point falls in; a point outside every NTA polygon (on the shoreline,
-- say) takes the nearest one and is flagged.
CREATE OR REPLACE TABLE complex_point_nta AS
WITH within AS (
  SELECT c.station_complex_id, n.nta_code, 0.0 AS dist_m
  FROM complex_point c JOIN nta n ON ST_Within(c.geom_2263, n.geom_2263)),
outside AS (
  SELECT c.station_complex_id,
         arg_min(n.nta_code, ST_Distance(c.geom_2263, n.geom_2263)) AS nta_code,
         min(ST_Distance(c.geom_2263, n.geom_2263)) * 0.3048 AS dist_m
  FROM complex_point c, nta n
  WHERE c.station_complex_id NOT IN (SELECT station_complex_id FROM within)
  GROUP BY c.station_complex_id)
SELECT *, dist_m > 0 AS nta_by_nearest FROM within UNION ALL SELECT *, true FROM outside;

-- Entrances riders can enter by (MTA Subway Entrances and Exits: 2024), with the NTA each is in.
-- Exit-only entrances are left out: the ridership data counts entries.
CREATE OR REPLACE TABLE entrance AS
SELECT e.complex_id AS station_complex_id, e.gtfs_stop_id, e.entrance_type,
       e.entrance_latitude::DOUBLE AS lat, e.entrance_longitude::DOUBLE AS lon,
       n.nta_code
FROM read_csv('ridership/data/raw/reference/mta_subway_entrances.csv', all_varchar = true) e
LEFT JOIN nta n
  ON ST_Within(to_2263(ST_Point(e.entrance_longitude::DOUBLE, e.entrance_latitude::DOUBLE)), n.geom_2263)
WHERE e.entry_allowed = 'YES';

-- Complex NTA = the NTA holding most of its entry points (ties go to the NTA of the complex
-- point, then to the lower code). Complexes with no entrance record keep the complex-point NTA.
-- Entrances rather than the station point, because by its point a station can land in a park (the
-- Central Park West stops fall in Central Park).
CREATE OR REPLACE TABLE complex_entrance_nta AS
WITH counts AS (
  SELECT station_complex_id, nta_code, count(*) AS n_entrances
  FROM entrance WHERE nta_code IS NOT NULL GROUP BY ALL),
ranked AS (
  SELECT c.*, sum(n_entrances) OVER (PARTITION BY station_complex_id)::BIGINT AS n_entrances_total,
         row_number() OVER (PARTITION BY station_complex_id
                            ORDER BY n_entrances DESC, (c.nta_code = p.nta_code) DESC, c.nta_code) AS rk
  FROM counts c LEFT JOIN complex_point_nta p USING (station_complex_id))
SELECT station_complex_id, nta_code, n_entrances, n_entrances_total
FROM ranked WHERE rk = 1;

CREATE OR REPLACE TABLE complex_nta AS
SELECT p.station_complex_id,
       coalesce(e.nta_code, p.nta_code) AS nta_code,
       CASE WHEN e.nta_code IS NOT NULL THEN 'entrances' ELSE 'station point' END AS nta_method,
       p.nta_code AS point_nta_code,
       e.n_entrances AS entrances_in_nta, e.n_entrances_total AS entrances_total,
       p.nta_by_nearest, p.dist_m
FROM complex_point_nta p LEFT JOIN complex_entrance_nta e USING (station_complex_id);

-- Ridership complexes: one row per station_complex_id seen in the hourly data, with the name it
-- carries on its latest day.
CREATE OR REPLACE TABLE ridership_complex AS
SELECT station_complex_id, transit_mode,
       arg_max(name_that_day, day) AS latest_name,
       arg_max(borough, day)       AS ridership_borough,
       count(DISTINCT name_that_day) AS n_names,
       min(day) AS first_day, max(day) AS last_day, count(*) AS days_with_rows
FROM station_day GROUP BY station_complex_id, transit_mode;

-- Join check: every ID in either source, and where it appears.
CREATE OR REPLACE TABLE complex_join_check AS
SELECT coalesce(r.station_complex_id, c.station_complex_id) AS station_complex_id,
       r.transit_mode, r.latest_name, c.stop_names,
       r.station_complex_id IS NOT NULL AS in_ridership,
       c.station_complex_id IS NOT NULL AS in_stations,
       r.first_day, r.last_day
FROM ridership_complex r FULL JOIN complex_point c USING (station_complex_id);

-- The station complex table used downstream: one row per ridership complex with a location.
CREATE OR REPLACE TABLE station_complex AS
SELECT r.station_complex_id, r.transit_mode, r.latest_name AS station_complex,
       c.stop_names, c.daytime_routes, c.n_stations, n.borough,
       ST_X(c.geom_2263) AS x_2263, ST_Y(c.geom_2263) AS y_2263,
       ST_Y(ST_Transform(c.geom_2263, 'EPSG:2263', 'EPSG:4326', always_xy := true)) AS lat,
       ST_X(ST_Transform(c.geom_2263, 'EPSG:2263', 'EPSG:4326', always_xy := true)) AS lon,
       cn.nta_code, n.nta_name, n.nta_type, n.cdta_code, n.cdta_name,
       cn.nta_method, cn.entrances_in_nta, cn.entrances_total,
       cn.point_nta_code, cn.nta_code <> cn.point_nta_code AS nta_differs_from_point,
       cn.nta_by_nearest, cn.dist_m AS nta_nearest_dist_m,
       sp.max_station_offset_m, sp.n_station_ntas, sp.station_ntas,
       r.first_day, r.last_day
FROM ridership_complex r
JOIN complex_point c USING (station_complex_id)
LEFT JOIN complex_nta cn USING (station_complex_id)
LEFT JOIN nta n USING (nta_code)
LEFT JOIN complex_spread sp USING (station_complex_id);

-- Results for the run log
SELECT in_ridership, in_stations, transit_mode, count(*) AS n,
       string_agg(station_complex_id || ' ' || coalesce(latest_name, stop_names), '; ') AS ids
FROM complex_join_check GROUP BY ALL ORDER BY ALL;
SELECT count(*) AS complexes, count(nta_code) AS with_nta, sum(nta_by_nearest::INT) AS point_outside_all_ntas,
       sum((nta_method = 'entrances')::INT) AS by_entrances,
       sum(nta_differs_from_point::INT) AS entrance_nta_differs_from_point_nta,
       sum((n_station_ntas > 1)::INT) AS stations_in_2plus_ntas, sum((nta_type <> 0)::INT) AS in_nonresidential_nta
FROM station_complex;
