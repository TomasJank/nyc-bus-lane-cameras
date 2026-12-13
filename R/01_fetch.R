library(tidyverse)
library(httr2)

dir.create("data", showWarnings = FALSE)

soql <- function(id, query, domain = "data.ny.gov", page = 50000) {
  out <- list()
  offset <- 0
  repeat {
    resp <- request(sprintf("https://%s/resource/%s.csv", domain, id)) |>
      req_url_query(`$query` = sprintf("%s limit %d offset %d", query, page, offset)) |>
      req_retry(max_tries = 6, is_transient = \(r) resp_status(r) %in% c(429, 500, 502, 503, 504),
                retry_on_failure = TRUE, backoff = \(i) 5 * 2^i) |>
      req_timeout(600) |>
      req_perform()
    chunk <- read_csv(resp_body_string(resp), col_types = cols(.default = "c"))
    out[[length(out) + 1]] <- chunk
    if (nrow(chunk) < page) break
    offset <- offset + page
  }
  bind_rows(out) |> type_convert(col_types = cols())
}

save_once <- function(file, f) {
  path <- file.path("data", file)
  if (file.exists(path)) return(invisible())
  message("fetching ", file)
  write_csv(f(), path)
}

# Camera routes and start dates
save_once("routes.csv", \() soql("ki2b-sg5y", "select route, program, implementation_date order by route, program"))

# Route-level speeds, already aggregated by the MTA (route x month x day type x period)
save_once("route_speeds.csv", \() soql("cudb-vcni",
  "select month, borough, day_type, trip_type, route_id, period, total_operating_time, total_mileage
   order by month, route_id, borough, day_type, period"))

# Segment speeds: weekday only, summed over hours into three periods, one request per month.
# Distance and time are multiplied by trips so the trip-weighted speed can be rebuilt later.
seg_query <- "select route_id, direction, timepoint_stop_id, next_timepoint_stop_id,
  case(hour_of_day in (7, 8, 9, 16, 17, 18), 'peak', hour_of_day between 10 and 15, 'midday', true, 'other') as period,
  sum(road_distance * bus_trip_count) as dist_x_trips,
  sum(average_travel_time * bus_trip_count) as min_x_trips,
  sum(bus_trip_count) as trips
  where year = %d and month = %d and day_of_week not in ('Saturday', 'Sunday')
  group by route_id, direction, timepoint_stop_id, next_timepoint_stop_id, period
  order by route_id, direction, timepoint_stop_id, next_timepoint_stop_id, period"

for (yr in 2023:2026) {
  save_once(sprintf("segment_speeds_%d.csv", yr), \() {
    id <- if (yr <= 2024) "58t6-89vi" else "kufs-yh3x"
    months <- if (yr == 2026) 1:11 else 1:12
    map(months, \(m) soql(id, sprintf(seg_query, yr, m)) |> mutate(year = yr, month = m)) |>
      list_rbind()
  })
}

# Congestion pricing context: weekday rush-hour speeds inside vs outside the pricing zone.
# Express buses are left out; they run on highways and would dominate the zone average.
save_once("cbd_speeds.csv", \() soql("r6db-kkzj",
  "select month, cbd_relation, sum(sum_mileage) as miles, sum(sum_time) as hours
   where day_type = 'Weekday' and hour_of_day in (7, 8, 9, 16, 17, 18) and route_type != 'Express'
   group by month, cbd_relation order by month, cbd_relation"))

seg_dict_query <-"select route_id, direction, timepoint_stop_id, next_timepoint_stop_id,
  max(route_type) as route_type, max(borough) as borough,
  max(timepoint_stop_name) as from_name, max(next_timepoint_stop_name) as to_name,
  avg(timepoint_stop_latitude) as from_lat, avg(timepoint_stop_longitude) as from_lon,
  avg(next_timepoint_stop_latitude) as to_lat, avg(next_timepoint_stop_longitude) as to_lon,
  avg(road_distance) as road_distance
  group by route_id, direction, timepoint_stop_id, next_timepoint_stop_id
  order by route_id, direction, timepoint_stop_id, next_timepoint_stop_id"

save_once("segments.csv", \() {
  bind_rows(soql("58t6-89vi", seg_dict_query), soql("kufs-yh3x", seg_dict_query)) |>
    summarise(across(c(route_type, borough, from_name, to_name), first),
              across(c(from_lat, from_lon, to_lat, to_lon, road_distance), mean),
              .by = c(route_id, direction, timepoint_stop_id, next_timepoint_stop_id))
})

# Camera detections, aggregated on the server
# Grouping all 7.6M rows by hour and weekday times out on the server, so these run one
# calendar year at a time and are added up here
by_year <- function(query) {
  map(2019:2026, \(y) soql("kh8p-hcbm", sprintf(query, sprintf(
    "first_occurrence >= '%d-01-01T00:00:00' and first_occurrence < '%d-01-01T00:00:00'", y, y + 1)))) |>
    list_rbind()
}

# dow: 0 = Sunday
save_once("viol_type_status_hour_dow.csv", \() by_year(
  "select violation_type, violation_status, date_extract_hh(first_occurrence) as hour,
   date_extract_dow(first_occurrence) as dow, count(*) as n where %s
   group by violation_type, violation_status, hour, dow order by violation_type, violation_status, hour, dow") |>
  summarise(n = sum(n), .by = c(violation_type, violation_status, hour, dow)))

save_once("viol_route_month.csv", \() by_year(
  "select bus_route_id, date_trunc_ym(first_occurrence) as month, violation_type, violation_status, count(*) as n
   where %s group by bus_route_id, month, violation_type, violation_status
   order by bus_route_id, month, violation_type, violation_status"))

save_once("viol_route_stop.csv", \() by_year(
  "select bus_route_id, violation_type, stop_id, max(bus_stop_latitude) as lat, max(bus_stop_longitude) as lon,
   count(*) as n where %s
   group by bus_route_id, violation_type, stop_id order by bus_route_id, violation_type, stop_id") |>
  summarise(lat = max(lat), lon = max(lon), n = sum(n), .by = c(bus_route_id, violation_type, stop_id)))

# vehicle_id is a hashed plate; it is only used to count how many detections each vehicle has
save_once("viol_per_vehicle.csv", \() bind_rows(
  soql("kh8p-hcbm",
    "select vehicle_id, count(*) as n where violation_status = 'VIOLATION ISSUED' and vehicle_id is not null
     group by vehicle_id |> select n, count(*) as vehicles group by n order by n") |>
    mutate(what = "tickets"),
  soql("kh8p-hcbm",
    "select vehicle_id, count(*) as n where vehicle_id is not null
     group by vehicle_id |> select n, count(*) as vehicles group by n order by n") |>
    mutate(what = "detections")))

save_once("viol_missing.csv", \() soql("kh8p-hcbm",
  "select count(*) as rows, count(distinct violation_id) as distinct_ids, count(bus_route_id) as has_route,
   count(stop_id) as has_stop, count(vehicle_id) as has_vehicle, count(violation_status) as has_status,
   count(violation_latitude) as has_lat, min(first_occurrence) as first, max(first_occurrence) as last"))

if (!file.exists("data/bus_lanes.geojson")) {
  message("fetching bus_lanes.geojson")
  request("https://data.cityofnewyork.us/resource/ycrg-ses3.geojson") |>
    req_url_query(`$limit` = 10000, `$order` = "segmentid") |>
    req_retry(max_tries = 6) |>
    req_perform(path = "data/bus_lanes.geojson")
}
