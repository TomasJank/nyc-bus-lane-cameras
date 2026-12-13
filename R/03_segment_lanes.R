source("R/00_common.R")
library(sf)
library(grid)

key <- c("route_id", "direction", "timepoint_stop_id", "next_timepoint_stop_id")
# 200 ft: wide enough to absorb the gap between the straight line and the street (checked on
# M15, Bx12, B44, M101), narrower than the ~400 ft to the next avenue over
buffer_ft <- 200
step_ft <- 50

segs <- read_csv("data/segments.csv", show_col_types = FALSE) |>
  filter(!is.na(from_lat), !is.na(to_lat), from_lat > 40, to_lat > 40) |>
  mutate(seg = row_number())

to_ft <- function(lon, lat) st_coordinates(st_transform(st_as_sf(tibble(lon, lat), coords = c("lon", "lat"), crs = 4326), 2263))
a <- to_ft(segs$from_lon, segs$from_lat)
b <- to_ft(segs$to_lon, segs$to_lat)
segs <- segs |>
  mutate(x0 = a[, 1], y0 = a[, 2], x1 = b[, 1], y1 = b[, 2],
         length_ft = sqrt((x1 - x0)^2 + (y1 - y0)^2),
         path_ratio = road_distance * 5280 / length_ft) |>
  filter(length_ft > 0)

# Congestion pricing zone: Manhattan south of 60th St. The polygon follows 60th St on the
# north side and runs down the middle of the Hudson and East Rivers.
cbd_zone <- st_polygon(list(rbind(
  c(-74.0000, 40.7767), c(-73.9560, 40.7580), c(-73.9650, 40.7450), c(-73.9680, 40.7300),
  c(-73.9720, 40.7140), c(-73.9850, 40.7070), c(-73.9960, 40.7040), c(-74.0120, 40.6980),
  c(-74.0250, 40.7000), c(-74.0170, 40.7500), c(-74.0000, 40.7767)))) |>
  st_sfc(crs = 4326) |> st_transform(2263)
in_cbd <- \(x, y) lengths(st_intersects(st_as_sf(tibble(x, y), coords = c("x", "y"), crs = 2263), cbd_zone)) > 0
segs <- segs |> mutate(cbd = in_cbd(x0, y0) | in_cbd(x1, y1))

# Points every ~50 ft along the straight line between the two timepoints
pts <- segs |>
  select(seg, x0, y0, x1, y1, length_ft) |>
  mutate(t = map(length_ft, \(l) seq(0, 1, length.out = max(2, ceiling(l / step_ft) + 1)))) |>
  unnest(t) |>
  mutate(x = x0 + t * (x1 - x0), y = y0 + t * (y1 - y0)) |>
  select(seg, x, y) |>
  st_as_sf(coords = c("x", "y"), crs = 2263)

# open_dates can hold several dates ("8/24/82, 10/10/10": opened, later upgraded). Keep the
# latest one, falling back to the latest of the year columns (mid-year) when no date parses.
lanes <- st_read("data/bus_lanes.geojson", quiet = TRUE) |>
  st_transform(2263) |>
  mutate(dates = map(str_extract_all(open_dates, "\\d{1,2}/\\d{1,2}/\\d{2,4}"), \(x) mdy(x, quiet = TRUE)),
         # two-digit years: "5/26/63" parses as 2063
         dates = map(dates, \(d) if_else(year(d) > 2026, d - years(100), d)),
         last_year = pmax(as.numeric(year1), as.numeric(year2), as.numeric(year3), na.rm = TRUE),
         changed = map2_vec(dates, last_year, \(d, y) if (any(!is.na(d))) max(d, na.rm = TRUE)
                            else if (!is.na(y) && y > 1900) make_date(y, 7, 1) else as.Date(NA)))

# Each point gets the latest open/upgrade date among lanes within the buffer (NA = no lane nearby)
near <- st_is_within_distance(pts, lanes, dist = buffer_ft)
pts$changed <- map_vec(near, \(i) if (length(i)) max(lanes$changed[i], na.rm = TRUE) else as.Date(NA)) |>
  suppressWarnings()
pts$lane <- lengths(near) > 0

seg_lane <- pts |>
  st_drop_geometry() |>
  summarise(n_pts = n(), lane_share = mean(lane), .by = seg)

lane_open <- pts |>
  st_drop_geometry() |>
  filter(lane) |>
  count(seg, changed, name = "pts")

# Which camera routes run along each segment (share of its points within the buffer of
# that route's own segment lines)
cams <- camera_routes()
cam_lines <- segs |>
  filter(route_id %in% cams$route_id) |>
  mutate(geometry = pmap(list(x0, y0, x1, y1), \(x0, y0, x1, y1) st_linestring(rbind(c(x0, y0), c(x1, y1)))) |> st_sfc(crs = 2263)) |>
  st_as_sf() |>
  group_by(route_id) |>
  summarise() |>
  st_buffer(buffer_ft)
cam_hit <- st_intersects(pts, cam_lines)
cam_overlap <- tibble(seg = pts$seg, cam = cam_hit) |>
  mutate(n_pts = n(), .by = seg) |>
  unnest(cam) |>
  count(seg, n_pts, cam, name = "hits") |>
  mutate(camera_route = cam_lines$route_id[cam], share = hits / n_pts) |>
  left_join(segs |> select(seg, route_id), by = "seg") |>
  filter(camera_route != route_id, share >= 0.5) |>
  select(seg, camera_route, share)

segments_classified <- segs |>
  left_join(seg_lane, by = "seg") |>
  select(seg, all_of(key), route_type, borough, from_name, to_name, road_distance, length_ft, path_ratio,
         cbd, n_pts, lane_share, from_lat, from_lon, to_lat, to_lon)

write_csv(segments_classified, "data/segments_classified.csv")
write_csv(lane_open, "data/segment_lane_open.csv")
write_csv(cam_overlap, "data/segment_camera_overlap.csv")

# Validation on three corridors with well-known lanes
check <- c("M15", "BX12", "B44")
segments_classified |>
  filter(route_id %in% c(check, paste0(check, "+"))) |>
  arrange(route_id, direction, from_name) |>
  transmute(route_id, direction, from_name, to_name, miles = round(road_distance, 2),
            path_ratio = round(path_ratio, 2), lane_share = round(lane_share, 2), cbd) |>
  write_csv("data/q2_validation_segments.csv")

lane_class <- \(s) cut(s, c(-Inf, 0.1, 0.5, Inf), right = FALSE,
                       labels = c("Little or no lane (<10%)", "Partial (10-50%)", "Mostly bus lane (50%+)"))

map_route <- function(r, title) {
  s <- segments_classified |> filter(route_id == r) |>
    mutate(class = lane_class(lane_share),
           geometry = pmap(list(from_lon, from_lat, to_lon, to_lat),
                           \(a, b, c, d) st_linestring(rbind(c(a, b), c(c, d)))) |> st_sfc(crs = 4326)) |>
    st_as_sf() |> st_transform(2263)
  box <- st_bbox(st_buffer(s, 1500))
  l <- st_crop(lanes, box)
  ggplot() +
    geom_sf(data = l, colour = "grey55", linewidth = 2.4) +
    geom_sf(data = s, aes(colour = class), linewidth = 1.1) +
    scale_colour_manual(values = c("Little or no lane (<10%)" = "#fdae61", "Partial (10-50%)" = "#abd9e9",
                                   "Mostly bus lane (50%+)" = "#2c7bb6"), drop = FALSE) +
    coord_sf(datum = NA) +
    labs(title = title, colour = NULL) +
    theme_void(14) +
    theme(legend.position = "none", plot.title = element_text(hjust = 0.5, face = "bold"))
}

legend_plot <- ggplot(tibble(class = lane_class(c(0, 0.3, 0.8)), x = 1:3), aes(x, x, colour = class)) +
  geom_line(linewidth = 2) +
  scale_colour_manual(values = c("Little or no lane (<10%)" = "#fdae61", "Partial (10-50%)" = "#abd9e9",
                                 "Mostly bus lane (50%+)" = "#2c7bb6")) +
  labs(colour = "Timepoint-to-timepoint segment:") + theme_void(15) + theme(legend.position = "top")

ragg::agg_png("figs/q2_validation_map.png", width = 10, height = 7.5, units = "in", res = 150, background = "white")
# ggplotGrob needs an open device; calling it earlier leaves a stray Rplots.pdf
leg <- ggplotGrob(legend_plot)$grobs
leg <- leg[[which(map_chr(leg, \(g) g$name) == "guide-box")]]
grid.newpage()
pushViewport(viewport(layout = grid.layout(4, 3, heights = unit(c(0.9, 0.5, 5.6, 0.5), "in"))))
grid.text("On local routes, the lane classification finds the lanes we know are there",
          x = unit(0.2, "in"), just = "left", gp = gpar(fontsize = 19, fontface = "bold"),
          vp = viewport(layout.pos.row = 1, layout.pos.col = 1:3))
pushViewport(viewport(layout.pos.row = 2, layout.pos.col = 1:3)); grid.draw(leg); popViewport()
walk2(check, c("M15 local (1st/2nd Av)", "Bx12 local (Fordham Rd)", "B44 local (Nostrand Av)"), \(r, t) {
  print(map_route(r, t), vp = viewport(layout.pos.row = 3, layout.pos.col = match(r, check)))
})
grid.text("Grey: DOT bus lanes. Coloured: straight line between consecutive timepoints, by share of its length within 200 ft of a lane.",
          x = unit(0.2, "in"), just = "left", gp = gpar(fontsize = 10.5, col = "grey35"),
          vp = viewport(layout.pos.row = 4, layout.pos.col = 1:3))
invisible(dev.off())

# A check that does not use the lane map: bus-lane detections (which can only happen in a
# lane) should sit mostly on segments classified as lanes. Each stop is matched to the
# nearest segment of its own route within 300 ft.
stops <- read_csv("data/viol_route_stop.csv", show_col_types = FALSE) |>
  filter(!is.na(lat), lat > 40) |>
  rename(route_id = bus_route_id)
seg_lines <- segments_classified |>
  mutate(geometry = pmap(list(from_lon, from_lat, to_lon, to_lat), \(a, b, c, d) st_linestring(rbind(c(a, b), c(c, d)))) |>
           st_sfc(crs = 4326)) |>
  st_as_sf() |> st_transform(2263)
stop_match <- stops |>
  filter(route_id %in% seg_lines$route_id) |>
  group_by(route_id) |>
  group_modify(\(d, g) {
    s <- seg_lines |> filter(route_id == g$route_id)
    p <- st_as_sf(d, coords = c("lon", "lat"), crs = 4326) |> st_transform(2263)
    i <- st_nearest_feature(p, s)
    d |> mutate(lane_share = s$lane_share[i], dist = as.numeric(st_distance(p, s[i, ], by_element = TRUE)))
  }) |>
  ungroup() |>
  filter(dist <= 300)
route_miles <- segments_classified |>
  filter(route_id %in% stop_match$route_id) |>
  mutate(class = lane_class(lane_share), violation_type = "Share of route miles (baseline)") |>
  count(violation_type, class, wt = road_distance)
detect_check <- stop_match |>
  mutate(class = lane_class(lane_share)) |>
  count(violation_type, class, wt = n) |>
  bind_rows(route_miles) |>
  mutate(share = n / sum(n), .by = violation_type)
write_csv(detect_check, "data/q2_detection_check.csv")
print(detect_check)
