source("R/00_common.R")

key <- c("route_id", "direction", "timepoint_stop_id", "next_timepoint_stop_id")
first_month <- mi(as.Date("2023-01-01"))
last_month <- mi(as.Date("2026-11-01"))

segs <- read_csv("data/segments_classified.csv", show_col_types = FALSE)
lane_open <- read_csv("data/segment_lane_open.csv", show_col_types = FALSE)
overlap <- read_csv("data/segment_camera_overlap.csv", show_col_types = FALSE)

seg_month <- list.files("data", "^segment_speeds_\\d{4}\\.csv$", full.names = TRUE) |>
  map(\(f) read_csv(f, show_col_types = FALSE)) |>
  list_rbind() |>
  mutate(m = year * 12 + month - 1) |>
  inner_join(segs |> select(seg, all_of(key)), by = key)

# Service type from the route speed table; the segment table's route_type mixes in school trips
service <- read_csv("data/route_speeds.csv", show_col_types = FALSE) |>
  count(route_id, trip_type, wt = total_mileage) |>
  slice_max(n, by = route_id, with_ties = FALSE) |>
  select(route_id, trip_type)

cams <- camera_routes()
first_cam <- cams |> summarise(S = mi(min(start)), .by = route_id)

# Routes whose cameras started when there is a full year of segment data on both sides
treated <- first_cam |> filter(S - 12 >= first_month, S + 12 <= last_month)
cohorts <- sort(unique(treated$S))

lane_class <- \(s) cut(s, c(-Inf, 0.1, 0.5, Inf), right = FALSE,
                       labels = c("Little or no lane", "Partial lane", "Mostly bus lane"))

# Before = 12 months before the start month, after = 12 months after it (the start month
# itself is left out). Both windows contain every calendar month once.
window_speeds <- function(S, per) {
  seg_month |>
    filter(period %in% per, between(m, S - 12, S + 12), m != S) |>
    mutate(win = if_else(m < S, "before", "after")) |>
    summarise(speed = 60 * sum(dist_x_trips) / sum(min_x_trips), miles = sum(dist_x_trips),
              hours = sum(min_x_trips) / 60, trips = sum(trips),
              months = n_distinct(m), .by = c(seg, route_id, win)) |>
    pivot_wider(names_from = win, values_from = c(speed, miles, hours, trips, months)) |>
    filter(months_before >= 10, months_after >= 10, trips_before >= 600, trips_after >= 600) |>
    mutate(S = S, chg = 100 * (speed_after / speed_before - 1))
}

cohort_segments <- function(S, per) {
  new_lane <- lane_open |>
    filter(between(mi(changed), S - 12, S + 12)) |>
    summarise(new_pts = sum(pts), .by = seg)
  window_speeds(S, per) |>
    left_join(first_cam |> rename(S_route = S), by = "route_id") |>
    mutate(group = case_when(S_route == S ~ "Camera routes",
                             is.na(S_route) | S_route > S + 12 ~ "Comparison routes")) |>
    filter(!is.na(group)) |>
    left_join(segs |> select(seg, borough, lane_share, cbd, path_ratio, length_ft, n_pts), by = "seg") |>
    left_join(service, by = "route_id") |>
    filter(trip_type %in% c("LCL/LTD", "SBS")) |>
    left_join(new_lane, by = "seg") |>
    left_join(overlap |> inner_join(first_cam |> rename(S_cam = S), by = c(camera_route = "route_id")) |>
                summarise(cam_before = any(S_cam < S), cam_by_end = any(S_cam <= S + 12), .by = seg),
              by = "seg") |>
    mutate(class = lane_class(lane_share),
           new_lane = coalesce(new_pts, 0) / n_pts >= 0.1,
           shared = if_else(group == "Camera routes", coalesce(cam_before, FALSE), coalesce(cam_by_end, FALSE)))
}

all_cohorts <- function(per = "peak") map(cohorts, \(S) cohort_segments(S, per)) |> list_rbind()

# Each camera-route segment's change minus the median change of comparison segments with
# the same lane class over the same months
adjust <- function(d) {
  ref <- d |> filter(group == "Comparison routes") |>
    summarise(ref = median(chg), n_ref = n(), .by = c(S, class))
  d |> filter(group == "Camera routes") |>
    inner_join(ref, by = c("S", "class")) |>
    mutate(adj = chg - ref)
}

main_filter <- \(d) d |> filter(!cbd, !new_lane, !shared)

boot_cluster <- function(x, cluster, reps = 2000) {
  set.seed(5702)
  ids <- unique(cluster)
  meds <- replicate(reps, {
    pick <- sample(ids, replace = TRUE)
    median(unlist(map(pick, \(i) x[cluster == i])))
  })
  tibble(median = median(x), lo = quantile(meds, 0.025), hi = quantile(meds, 0.975),
         segments = length(x), routes = length(ids))
}

summarise_spec <- function(d) {
  adjust(d) |>
    group_by(class) |>
    group_modify(\(g, k) bind_cols(boot_cluster(g$adj, g$route_id),
                                   tibble(raw = median(g$chg), comparison = median(g$ref),
                                          faster = mean(g$adj > 0)))) |>
    ungroup()
}

peak <- all_cohorts("peak")
midday <- all_cohorts("midday")
write_csv(peak, "data/q2_segment_changes_peak.csv")

no_queens <- \(d) d |> filter(!(group == "Camera routes" & str_starts(route_id, "Q")))
specs <- list(
  "Main: weekday rush hour, outside the pricing zone" = main_filter(peak),
  "Weekday midday (10 AM-4 PM)" = main_filter(midday),
  "Pricing-zone segments only" = peak |> filter(cbd, !new_lane, !shared),
  "Keep segments where a lane opened or changed in the window" = peak |> filter(!cbd, !shared),
  "Keep streets shared with other camera routes" = peak |> filter(!cbd, !new_lane),
  "Drop winding segments (road 1.5x the straight line)" = main_filter(peak) |> filter(path_ratio <= 1.5),
  "Short segments only (straight line under 1 mile)" = main_filter(peak) |> filter(length_ft < 5280),
  "Drop Queens camera routes (bus network redesign 2025)" = main_filter(peak) |> no_queens(),
  "Sept 2024 routes only (largest group)" = main_filter(peak) |> filter(S == mi(as.Date("2024-09-01")))
)
q2_summary <- imap(specs, \(d, s) summarise_spec(d) |> mutate(spec = s)) |> list_rbind() |>
  relocate(spec)
write_csv(q2_summary, "data/q2_summary.csv")
print(q2_summary, n = 50, width = 200)

main <- adjust(specs[[1]])
write_csv(main, "data/q2_main_segments.csv")

# Pooled version (all segments' distance over all time, trip-weighted), closer to how a
# headline "buses were X% faster in bus lanes" might be computed
pooled <- specs[[1]] |>
  summarise(speed_before = sum(miles_before) / sum(hours_before),
            speed_after = sum(miles_after) / sum(hours_after),
            segments = n(), .by = c(group, class)) |>
  mutate(chg = 100 * (speed_after / speed_before - 1)) |>
  arrange(class, group)
write_csv(pooled, "data/q2_pooled.csv")
print(pooled)

counts <- bind_rows(
  peak |> count(group, class, cbd, new_lane, shared) |> mutate(stage = "eligible"),
  specs[[1]] |> count(group, class) |> mutate(stage = "main"))
write_csv(counts, "data/q2_counts.csv")

per_route <- main |>
  filter(class != "Partial lane") |>
  summarise(adj = median(adj), segments = n(), .by = c(route_id, S, class))
write_csv(per_route, "data/q2_per_route.csv")

# Month-by-month path: each camera segment's speed relative to its own before-year,
# minus the same for comparison segments of the same lane class
rel_month <- function(d) {
  base <- d |> select(seg, S, group, class, route_id, speed_before)
  seg_month |>
    filter(period == "peak") |>
    inner_join(base, by = c("seg", "route_id"), relationship = "many-to-many") |>
    filter(between(m - S, -12, 12)) |>
    mutate(rel = m - S, idx = 100 * ((60 * dist_x_trips / min_x_trips) / speed_before - 1))
}
rm_main <- rel_month(specs[[1]])
path <- rm_main |>
  filter(group == "Camera routes") |>
  inner_join(rm_main |> filter(group == "Comparison routes") |>
               summarise(ref = median(idx), .by = c(S, class, rel)),
             by = c("S", "class", "rel")) |>
  summarise(gap = median(idx - ref), segments = n(), .by = c(class, rel)) |>
  arrange(class, rel)
write_csv(path, "data/q2_event_path.csv")

# Figures
cls_cols <- c("Mostly bus lane" = "#2166ac", "Partial lane" = "#92c5de", "Little or no lane" = "#d6604d")
pct <- \(x) paste0(if_else(x > 0, "+", ""), x, "%")

m1 <- q2_summary |> filter(spec == names(specs)[1]) |>
  mutate(class = fct_relevel(class, "Little or no lane", "Partial lane", "Mostly bus lane"))
lane_row <- m1 |> filter(class == "Mostly bus lane")
dots <- m1 |>
  select(class, `Camera routes` = raw, `Comparison routes, same months` = comparison) |>
  pivot_longer(-class, names_to = "group", values_to = "chg")
p1 <- ggplot(dots, aes(chg, class)) +
  geom_vline(xintercept = 0, colour = "grey40") +
  geom_line(aes(group = class), colour = "grey70", linewidth = 1.5) +
  geom_point(aes(colour = group), size = 5) +
  geom_text(data = m1, aes(x = max(c(raw, comparison)) + 0.15, label = sprintf("difference %+.1f%% (%+.1f to %+.1f)\n%d segments, %d routes", median, lo, hi, segments, routes)),
            hjust = 0, size = 4.3, lineheight = 0.9) +
  scale_colour_manual(values = c("Camera routes" = "#2166ac", "Comparison routes, same months" = "grey55")) +
  scale_x_continuous(labels = pct, expand = expansion(mult = c(0.1, 0.9))) +
  labs(x = "Median change in weekday rush-hour speed, year after vs year before cameras",
       y = NULL, colour = NULL,
       title = "Where the bus lanes are, camera routes did not speed up more than other routes",
       subtitle = "Segments between major stops, outside the pricing zone. MTA figure for bus lanes: +5%",
       caption = "Data: MTA segment speeds (58t6-89vi, kufs-yh3x), DOT bus lanes (ycrg-ses3). 'Difference': median of each camera segment's change minus\nthe median change of comparison segments with the same lane status over the same months; brackets: 95% interval from resampling routes.") +
  theme_proj() + theme(panel.grid.major.y = element_blank())
save_fig(p1, "q2_lane_vs_nolane.png", h = 5.5)

sens <- q2_summary |> filter(class != "Partial lane") |>
  mutate(spec = fct_rev(fct_inorder(spec)), class = fct_rev(class))
p2 <- ggplot(sens, aes(median, spec, colour = class)) +
  geom_vline(xintercept = 0, colour = "grey40") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, orientation = "y", linewidth = 1,
                position = position_dodge(width = 0.6)) +
  geom_point(size = 3, position = position_dodge(width = 0.6)) +
  scale_colour_manual(values = cls_cols, breaks = c("Mostly bus lane", "Little or no lane")) +
  scale_x_continuous(labels = pct) +
  scale_y_discrete(labels = label_wrap(30)) +
  labs(x = "Camera-route segments' change minus comparison segments' change\n(median; bar: 95% interval from resampling routes)",
       y = NULL, colour = NULL,
       title = "No version of the check finds a bus-lane gain near the MTA's +5%") +
  theme_proj(15) + theme(panel.grid.major.y = element_blank())
save_fig(p2, "q2_sensitivity.png", h = 8)

pr <- per_route |> filter(class == "Mostly bus lane") |>
  mutate(cohort = format(mi_date(S), "%b %Y"))
p3 <- ggplot(pr, aes(adj, fct_reorder(route_id, adj))) +
  geom_vline(xintercept = 0, colour = "grey40") +
  geom_vline(xintercept = 5, colour = "#b2182b", linetype = "dashed") +
  geom_point(aes(size = segments), colour = "#2166ac") +
  annotate("text", x = 5.3, y = 1, label = "MTA: +5% in\nbus lanes", hjust = 0, vjust = 0, colour = "#b2182b", size = 4.3) +
  scale_size_area(max_size = 6, breaks = c(1, 3, 6)) +
  scale_x_continuous(labels = pct, expand = expansion(mult = c(0.05, 0.2))) +
  labs(x = "Median change on bus-lane segments, minus comparison bus-lane segments",
       y = NULL, size = "Lane segments",
       title = sprintf("%d of %d camera routes gained on their bus-lane segments",
                       sum(pr$adj > 0), nrow(pr)),
       subtitle = "Weekday rush hour, year after vs year before cameras") +
  theme_proj() + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 12))
save_fig(p3, "q2_per_route.png", h = 7.5)

pth <- path |> filter(class != "Partial lane")
p4 <- ggplot(pth, aes(rel, gap, colour = class)) +
  annotate("rect", xmin = -0.5, xmax = 0.5, ymin = -Inf, ymax = Inf, fill = "grey90") +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.8) +
  geom_text(data = filter(pth, rel == 12), aes(label = class), hjust = -0.1, size = 4.5) +
  scale_colour_manual(values = cls_cols, guide = "none") +
  scale_x_continuous(breaks = seq(-12, 12, 3), expand = expansion(mult = c(0.03, 0.3))) +
  scale_y_continuous(labels = pct) +
  labs(x = "Months since cameras started", y = "Speed vs own year before,\nminus comparison segments",
       title = "No lasting jump in bus-lane speeds after cameras start",
       subtitle = "Median across segments, weekday rush hour, outside the pricing zone") +
  theme_proj()
save_fig(p4, "q2_event_path.png")

# Context: why pricing-zone segments are kept apart
cbd <- read_csv("data/cbd_speeds.csv", show_col_types = FALSE) |>
  mutate(month = as.Date(month), speed = miles / hours,
         zone = if_else(cbd_relation == "CBD", "Inside the pricing zone", "Rest of the city")) |>
  filter(month < as.Date("2026-12-01"))
yoy <- cbd |>
  mutate(y = year(month)) |>
  filter(month(month) %in% 2:11, y %in% 2024:2025) |>
  summarise(speed = sum(miles) / sum(hours), .by = c(zone, y)) |>
  summarise(chg = 100 * (speed[y == 2025] / speed[y == 2024] - 1), .by = zone)
write_csv(yoy, "data/q2_cbd_yoy.csv")
p5 <- ggplot(cbd, aes(month, speed, colour = zone)) +
  geom_vline(xintercept = as.Date("2025-01-05"), colour = "grey50", linetype = "dashed") +
  annotate("text", x = as.Date("2024-12-20"), y = 8.3, label = "congestion pricing\nstarts Jan 5, 2025",
           hjust = 1, vjust = 1, size = 4.2, colour = "grey30") +
  geom_line(linewidth = 1.2) +
  geom_text(data = filter(cbd, month == max(month)), aes(label = zone), hjust = -0.05, size = 4.5) +
  scale_colour_manual(values = c("Inside the pricing zone" = "#d95f02", "Rest of the city" = "#1b9e77"), guide = "none") +
  scale_x_date(expand = expansion(mult = c(0.02, 0.3))) +
  labs(x = NULL, y = "Average bus speed (mph)",
       title = sprintf("Pricing-zone buses ran %+.1f%% faster in 2025 than 2024, vs %+.1f%% elsewhere",
                       yoy$chg[yoy$zone == "Inside the pricing zone"], yoy$chg[yoy$zone == "Rest of the city"]),
       subtitle = "Local, limited and SBS buses, weekday rush hour; Feb-Nov of each year",
       caption = "Data: MTA CBD Bus Speeds (r6db-kkzj). This is why pricing-zone segments are analysed separately.") +
  theme_proj()
save_fig(p5, "q2_cbd_context.png")
