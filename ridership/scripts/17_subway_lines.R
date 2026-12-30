# 17_subway_lines.R
# Builds the subway lines the map draws for orientation, from the MTA's static GTFS (data/shared/gtfs/,
# feed of 26 May to 31 October 2026). Each route's line is the union of
# the shapes its trips run on, leaving out shapes that carry under 2% of the route's trips (one-off
# reroutes); built in EPSG:2263 and written in EPSG:4326 for leaflet. It also lists each station complex's
# daytime routes (the MTA's own Stations and Complexes list) with their GTFS colors, for the route bullets;
# a shuttle ("S") is matched to the shuttle line nearest the station. Display only: nothing measured uses it.
# Writes ridership/data/final/subway_lines.geojson and station_routes.parquet.
#
# Usage (from the repository's top folder): Rscript ridership/scripts/17_subway_lines.R

suppressPackageStartupMessages({
  library(data.table); library(sf); library(arrow); library(here)
})

gtfs <- function(f) fread(here("data", "shared", "gtfs", f), colClasses = "character")
routes <- gtfs("routes.txt")[route_type == "1"]                        # subway (the Staten Island Railway is type 2)
trips <- gtfs("trips.txt")[route_id %in% routes$route_id]
shapes <- gtfs("shapes.txt")[, `:=`(seq = as.integer(shape_pt_sequence), lat = as.numeric(shape_pt_lat),
                                     lon = as.numeric(shape_pt_lon))][order(shape_id, seq)]
feed <- gtfs("feed_info.txt")

# Shapes each route runs on, with their share of its trips; keep those with 2% or more.
use <- trips[, .N, by = .(route_id, shape_id)][, share := N / sum(N), by = route_id][share >= 0.02]
dropped <- trips[, .N, by = .(route_id, shape_id)][, share := N / sum(N), by = route_id][share < 0.02]

shape_lines <- shapes[shape_id %in% use$shape_id, .(geometry = list(st_linestring(cbind(lon, lat)))), by = shape_id]
shape_sf <- st_transform(st_sf(shape_id = shape_lines$shape_id, geometry = st_sfc(shape_lines$geometry, crs = 4326)), 2263)

# One line per route: its shapes unioned (shared track counted once), simplified to 15 ft.
route_geom <- lapply(routes$route_id, function(r) {
  g <- st_union(shape_sf[shape_sf$shape_id %in% use[route_id == r]$shape_id, ])
  st_simplify(st_line_merge(g), dTolerance = 15)
})
lines <- st_sf(route_id = routes$route_id, short_name = routes$route_short_name,
               color = paste0("#", routes$route_color), text_color = paste0("#", routes$route_text_color),
               geometry = do.call(c, route_geom))
lines <- lines[!st_is_empty(lines), ]

# Each station complex's daytime routes, in the MTA's order, with their colors.
st <- as.data.table(read_parquet(here("ridership", "data", "final", "station_complex.parquet")))[transit_mode == "subway"]
sr <- st[, .(short_name = strsplit(daytime_routes, " ")[[1]]), by = .(station_complex_id, x_2263, y_2263)]
sr[, ord := seq_len(.N), by = station_complex_id]
# Lettered and numbered routes are one route each; the three shuttles share "S": take the nearest one.
plain <- unique(as.data.table(st_drop_geometry(lines))[short_name != "S" & !route_id %in% c("FX", "6X", "7X")], by = "short_name")
sr <- merge(sr, plain[, .(short_name, route_id)], by = "short_name", all.x = TRUE)
shuttles <- lines[lines$short_name == "S", ]
s_rows <- sr[short_name == "S"]
if (nrow(s_rows)) {
  pts <- st_as_sf(s_rows, coords = c("x_2263", "y_2263"), crs = 2263)
  d <- st_distance(pts, shuttles)
  s_rows[, `:=`(route_id = shuttles$route_id[apply(d, 1, which.min)], dist_ft = apply(d, 1, min))]
  sr[s_rows, on = .(station_complex_id, short_name), route_id := i.route_id]
  cat("Shuttle stations matched to the nearest shuttle line:\n")
  print(merge(s_rows[, .(station_complex_id, route_id, dist_ft = round(dist_ft))],
              st[, .(station_complex_id, station_complex)], by = "station_complex_id")[order(route_id)])
}
cols <- as.data.table(st_drop_geometry(lines))[, .(route_id, color, text_color)]
sr <- merge(sr, cols, by = "route_id", all.x = TRUE)[order(station_complex_id, ord)]
stopifnot(!anyNA(sr$route_id))

out <- here("ridership", "data", "final")
st_write(st_transform(lines, 4326), file.path(out, "subway_lines.geojson"), delete_dsn = TRUE, quiet = TRUE)
write_parquet(sr[, .(station_complex_id, ord, short_name, route_id, color, text_color)], file.path(out, "station_routes.parquet"))

cat(sprintf("GTFS feed %s (%s to %s). %d routes drawn; %d of %d shapes kept; %d shapes left out (under 2%% of their route's trips: %d trips).\n",
            feed$feed_version, feed$feed_start_date, feed$feed_end_date, nrow(lines),
            uniqueN(use$shape_id), uniqueN(trips$shape_id), nrow(dropped), sum(dropped$N)))
cat(sprintf("%d station complexes, %d station-route pairs.\n", uniqueN(sr$station_complex_id), nrow(sr)))
