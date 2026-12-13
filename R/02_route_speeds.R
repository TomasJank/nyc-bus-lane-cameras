source("R/00_common.R")

cams <- camera_routes()

pk <- read_csv("data/route_speeds.csv", show_col_types = FALSE) |>
  filter(day_type == 1, period == "Peak", route_id != "ALL") |>
  summarise(speed = sum(total_mileage) / sum(total_operating_time),
            miles = sum(total_mileage),
            trip_type = trip_type[which.max(total_mileage)],
            .by = c(route_id, month)) |>
  mutate(m = mi(as.Date(month)))

route_type <- pk |> count(route_id, trip_type, wt = miles) |>
  slice_max(n, by = route_id, with_ties = FALSE) |> select(route_id, trip_type)

cam_dates <- cams |> mutate(c = mi(start)) |> select(route_id, program, c)
first_cam <- cam_dates |> summarise(c = min(c), .by = route_id)
siblings <- setdiff(cams$local_sibling, cams$route_id)

# Mean monthly speed in the k months before and after each candidate start month c,
# for every route; a window needs at least 75% of its months.
window_change <- function(cs, k) {
  pk |>
    select(route_id, m, speed) |>
    inner_join(tibble(c = cs, lo = c - k, hi = c + k), join_by(between(m, lo, hi))) |>
    mutate(rel = m - c) |>
    summarise(before = if (sum(rel < 0) >= 0.75 * k) mean(speed[rel < 0]) else NA,
              after = if (sum(rel > 0) >= 0.75 * k) mean(speed[rel > 0]) else NA,
              .by = c(route_id, c)) |>
    mutate(chg = 100 * (after / before - 1)) |>
    filter(!is.na(chg))
}

# Comparison routes for each start month: no cameras within 2 years of it (or never), same
# service type. Nearly every SBS route got cameras, so when fewer than 5 SBS routes qualify
# the SBS route is compared with local/limited routes instead.
control_sets <- function(events, wc, controls = "pm24", drop_siblings = TRUE, all_dates = TRUE, fallback = TRUE) {
  dates <- if (all_dates) cam_dates else first_cam
  elig <- route_type |>
    filter(trip_type != "EXP", !(drop_siblings & route_id %in% siblings)) |>
    cross_join(distinct(events, c)) |>
    left_join(dates |> select(route_id, cc = c), by = "route_id", relationship = "many-to-many") |>
    summarise(ok = if (controls == "never") all(is.na(cc)) else all(is.na(cc) | abs(cc - c) > 24),
              .by = c(c, trip_type, route_id)) |>
    filter(ok) |>
    semi_join(wc, by = c("route_id", "c"))
  events |>
    distinct(c, ev_type = trip_type) |>
    left_join(elig, by = "c", relationship = "many-to-many") |>
    mutate(n_same = sum(trip_type == ev_type), .by = c(c, ev_type)) |>
    filter(trip_type == ev_type | (fallback & n_same < 5 & trip_type == "LCL/LTD")) |>
    mutate(ctrl_type = if_else(n_same < 5 & fallback, "LCL/LTD", ev_type)) |>
    select(c, trip_type = ev_type, ctrl_type, route_id)
}

# Each treated route's change minus the median change of its comparison routes
did <- function(events, k = 12, ...) {
  wc <- window_change(unique(events$c), k)
  ev <- events |>
    left_join(route_type, by = "route_id") |>
    inner_join(wc, by = c("route_id", "c"))
  ctrl <- control_sets(ev, wc, ...) |>
    inner_join(wc |> select(route_id, c, chg), by = c("route_id", "c")) |>
    summarise(ctrl = median(chg), n_ctrl = n(), ctrl_type = first(ctrl_type), .by = c(c, trip_type)) |>
    filter(n_ctrl >= 5)
  ev |>
    inner_join(ctrl, by = c("c", "trip_type")) |>
    mutate(diff = chg - ctrl, start = mi_date(c))
}

events_first <- first_cam |> left_join(cam_dates, by = c("route_id", "c"))
events_reenrol <- cam_dates |> filter(program == "ACE", route_id %in% cam_dates$route_id[cam_dates$program == "ABLE"])
covid <- \(d) d |> filter(start > as.Date("2022-06-01"))

# The proposal's version: first date only, M14 not matched, local siblings allowed as controls
proposal_events <- cams |> filter(!route_id %in% c("M14A+", "M14D+")) |>
  summarise(c = mi(min(start)), .by = route_id)

specs <- list(
  "Main: 12 months, controls not treated within 2 years" = did(events_first),
  "Same-type controls only (drops SBS routes with too few)" = did(events_first, fallback = FALSE),
  "Controls: only routes that never got cameras" = did(events_first, controls = "never"),
  "6-month windows" = did(events_first, k = 6),
  "Drop starts with COVID in the window (before mid-2022)" = covid(did(events_first)),
  "Expansion routes only (cameras from 2024)" = did(events_first) |> filter(start >= as.Date("2024-01-01")),
  "Proposal's rules (no M14 fix, local twins as controls)" = did(proposal_events, drop_siblings = FALSE, all_dates = FALSE, fallback = FALSE),
  "Old routes adding double-parking/bus-stop cameras (2024)" = did(events_reenrol)
)

route_did <- imap(specs, \(d, s) d |> mutate(spec = s)) |> list_rbind() |>
  select(spec, route_id, start, trip_type, ctrl_type, before, after, chg, ctrl, n_ctrl, diff)
write_csv(route_did, "data/q1_route_did.csv")

q1_summary <- route_did |>
  summarise(boot_median(diff), mean = mean(diff), positive = sum(diff > 0),
            above5 = sum(diff >= 5), raw_median = median(chg), ctrl_median = median(ctrl), .by = spec)
write_csv(q1_summary, "data/q1_summary.csv")
print(q1_summary, width = 200)

# Month-by-month path around the start, for the main spec
main <- specs[[1]]
k <- 12
rel_speed <- pk |>
  select(route_id, m, speed) |>
  inner_join(tibble(c = unique(main$c), lo = c - k, hi = c + k), join_by(between(m, lo, hi))) |>
  mutate(rel = m - c) |>
  mutate(base = mean(speed[rel < 0]), idx = 100 * (speed / base - 1), .by = c(route_id, c))
ctrl_sets <- control_sets(main, window_change(unique(main$c), k))
ctrl_path <- ctrl_sets |>
  inner_join(rel_speed, by = c("route_id", "c"), relationship = "many-to-many") |>
  summarise(ctrl_idx = median(idx), .by = c(c, trip_type, rel))
event_path <- main |> select(route_id, c, trip_type) |>
  inner_join(rel_speed, by = c("route_id", "c"), relationship = "many-to-many") |>
  inner_join(ctrl_path, by = c("c", "trip_type", "rel")) |>
  mutate(gap = idx - ctrl_idx) |>
  summarise(median_gap = median(gap), q25 = quantile(gap, 0.25), q75 = quantile(gap, 0.75), routes = n(), .by = rel) |>
  arrange(rel)
write_csv(event_path, "data/q1_event_path.csv")

# Figures
main_s <- q1_summary |> slice(1)
d1 <- main |> mutate(wave = if_else(start < as.Date("2024-01-01"), "First wave (2019-23)", "Expansion (2024-25)"))
p1 <- ggplot(d1, aes(diff, fct_reorder(route_id, diff), colour = wave)) +
  geom_vline(xintercept = 0, colour = "grey40") +
  geom_point(size = 2.6) +
  geom_text(data = filter(d1, rank(-diff) <= 3), aes(label = route_id), hjust = -0.35, size = 4.5, show.legend = FALSE) +
  geom_text(data = filter(d1, rank(diff) <= 3), aes(label = route_id), hjust = 1.35, size = 4.5, show.legend = FALSE) +
  scale_colour_manual(values = c("First wave (2019-23)" = "#08519c", "Expansion (2024-25)" = "#6baed6")) +
  scale_x_continuous(labels = \(x) paste0(if_else(x > 0, "+", ""), x, "%"), breaks = c(-5, 0, 5),
                     expand = expansion(mult = 0.15)) +
  scale_y_discrete(expand = expansion(add = 1.5)) +
  coord_cartesian(clip = "off") +
  labs(x = "Change in weekday rush-hour speed, year after vs year before cameras,\nminus the typical change on comparison routes",
       y = sprintf("%d routes, sorted", nrow(d1)), colour = NULL,
       title = sprintf("Whole routes changed little after cameras: median %+.1f%% across %d routes", main_s$median, main_s$n),
       subtitle = sprintf("%d of %d routes moved by less than 2%% either way; %d of %d were faster than comparison routes",
                          sum(abs(d1$diff) < 2), nrow(d1), main_s$positive, main_s$n),
       caption = "Data: MTA Bus Speeds (cudb-vcni), camera-enforced routes (ki2b-sg5y).\nComparison routes: no cameras within 2 years of the start date, same service type where possible.") +
  theme_proj() +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())
save_fig(p1, "q1_route_dots.png", h = 7.5)

sens <- q1_summary |> mutate(spec = fct_rev(fct_inorder(spec)), main = row_number() == 1)
p2 <- ggplot(sens, aes(median, spec)) +
  geom_vline(xintercept = 0, colour = "grey40") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, orientation = "y", linewidth = 1, colour = "grey60") +
  geom_point(aes(colour = main), size = 3.5, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%+.1f%%  (%d routes)", median, n)), vjust = -0.9, size = 4.2) +
  scale_colour_manual(values = c(`TRUE` = "#08519c", `FALSE` = "grey20")) +
  scale_x_continuous(labels = \(x) paste0(if_else(x > 0, "+", ""), x, "%")) +
  scale_y_discrete(labels = label_wrap(32)) +
  labs(x = "Median route change vs comparison routes (bar: 95% bootstrap interval)", y = NULL,
       title = "Every version of the route comparison lands within 1% of zero",
       caption = "Each row repeats the route-level comparison with one choice changed.") +
  theme_proj(15) + theme(panel.grid.major.y = element_blank())
save_fig(p2, "q1_sensitivity.png", h = 7.5)

p3 <- ggplot(event_path, aes(rel, median_gap)) +
  annotate("rect", xmin = -0.5, xmax = 0.5, ymin = -Inf, ymax = Inf, fill = "grey90") +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_ribbon(aes(ymin = q25, ymax = q75), fill = "#6baed6", alpha = 0.35) +
  geom_line(colour = "#08519c", linewidth = 1.2) +
  geom_point(colour = "#08519c", size = 2) +
  annotate("text", x = 0.7, y = max(event_path$q75), label = "cameras start", hjust = 0, size = 4.5, colour = "grey30") +
  annotate("text", x = 12, y = event_path$q75[event_path$rel == 12], label = "middle half\nof routes",
           hjust = 1, vjust = -0.3, size = 4, colour = "#2171b5") +
  scale_x_continuous(breaks = seq(-12, 12, 3)) +
  scale_y_continuous(labels = \(x) paste0(if_else(x > 0, "+", ""), x, "%")) +
  labs(x = "Months since cameras started on the route",
       y = "Speed vs the route's own\nyear before, minus comparison",
       title = "No jump in route speed when the cameras switch on",
       subtitle = sprintf("Median across %d camera routes, weekday rush hour", nrow(main)),
       caption = "Each route's monthly speed relative to its pre-camera year average, minus the median of comparison routes over the same months.") +
  theme_proj()
save_fig(p3, "q1_event_path.png")
