source("R/00_common.R")

routes <- read_csv("data/routes.csv", show_col_types = FALSE) |>
  mutate(start = as.Date(implementation_date))
first_start <- routes |> summarise(program = first(program, order_by = start), start = min(start), .by = route)

vm <- read_csv("data/viol_route_month.csv", show_col_types = FALSE) |>
  mutate(month = as.Date(month), type = str_to_sentence(str_remove(violation_type, "MOBILE ")))

route_match <- vm |>
  summarise(n = sum(n), .by = bus_route_id) |>
  mutate(matched = bus_route_id %in% routes$route)
write_csv(route_match |> filter(!matched), "data/q4_unmatched_route_ids.csv")

# Bus-miles per route and month (all day types and periods) from the route speed table
miles <- read_csv("data/route_speeds.csv", show_col_types = FALSE) |>
  mutate(month = as.Date(month)) |>
  summarise(miles = sum(total_mileage), .by = c(route_id, month))
route_miles <- routes |> distinct(route) |>
  mutate(route_id = map(route, \(r) split_ids[[r]] %||% r)) |>
  unnest(route_id) |>
  inner_join(miles, by = "route_id") |>
  summarise(miles = sum(miles), .by = c(route, month))

# Only routes whose first cameras came with the 2024 expansion: all three violation types
# start on the same day there. Month 0 is partial, and from Oct 2026 the file is incomplete
# (tickets not yet posted), so it stops at Sep 2026.
rates <- vm |>
  filter(month < as.Date("2026-10-01")) |>
  summarise(detections = sum(n), tickets = sum(n[violation_status %in% "VIOLATION ISSUED"]),
            .by = c(bus_route_id, month, type)) |>
  inner_join(first_start |> filter(program == "ACE"), by = c(bus_route_id = "route")) |>
  mutate(k = mi(month) - mi(start)) |>
  filter(k >= 1, k <= 24) |>
  inner_join(route_miles, by = c(bus_route_id = "route", "month")) |>
  mutate(det_rate = 1000 * detections / miles, tix_rate = 1000 * tickets / miles)
write_csv(rates, "data/q4_route_month_rates.csv")

all_types <- rates |>
  summarise(detections = sum(detections), tickets = sum(tickets), miles = first(miles),
            .by = c(bus_route_id, start, k, month)) |>
  mutate(det_rate = 1000 * detections / miles, tix_rate = 1000 * tickets / miles)

# Each ACE route starts with a 60-day warning period, so fines start in month 2-3. The main
# comparison is the first fine-bearing year (months 3-12) against the same calendar months a
# year later (months 15-24); only the Sept 2024 routes have both by Sep 2026.
change <- function(d, early_k, late_k, drop_jan_feb = FALSE) {
  d |>
    filter(!(drop_jan_feb & month(month) %in% 1:2)) |>
    summarise(early = mean(det_rate[k %in% early_k]), late = mean(det_rate[k %in% late_k]),
              early_t = mean(tix_rate[k %in% early_k]), late_t = mean(tix_rate[k %in% late_k]),
              has_late = max(k) >= max(late_k), .by = c(bus_route_id, start)) |>
    filter(has_late, !is.na(early), !is.na(late)) |>
    mutate(ratio = late / early, ratio_t = late_t / early_t)
}
changes <- list(
  "Main: months 3-12 vs 15-24 (same calendar months)" = change(all_types, 3:12, 15:24),
  "Same, leaving out Jan-Feb (Feb 2026 spike)" = change(all_types, 3:12, 15:24, drop_jan_feb = TRUE),
  "Months 3-5 vs 12-14 (more routes, different seasons)" = change(all_types, 3:5, 12:14)
)
q4_learning <- imap(changes, \(d, s) tibble(spec = s, routes = nrow(d), median_change = median(d$ratio) - 1,
                                             fell = sum(d$ratio < 1), halved = sum(d$ratio <= 0.5),
                                             median_change_tickets = median(d$ratio_t) - 1)) |>
  list_rbind()
write_csv(q4_learning, "data/q4_learning_summary.csv")
print(q4_learning, width = 200)
first_year <- changes[[1]]
write_csv(imap(changes, \(d, s) mutate(d, spec = s)) |> list_rbind(), "data/q4_route_changes.csv")

sept <- first_year$bus_route_id
idx <- rates |>
  filter(bus_route_id %in% sept) |>
  mutate(base = mean(det_rate[k %in% 3:12]), .by = c(bus_route_id, type)) |>
  filter(base > 0) |>
  mutate(index = 100 * det_rate / base)
idx_med <- idx |>
  summarise(index = median(index), routes = n(), .by = c(type, k, month))
write_csv(idx_med, "data/q4_index_by_type.csv")

type_cols <- c("Bus lane" = "#1b9e77", "Bus stop" = "#d95f02", "Double parked" = "#7570b3")
ends <- idx_med |> filter(k == max(k), .by = type) |>
  mutate(label = recode(type, "Double parked" = "Double parking"), y = index + c(8, 0, -9)[rank(-index)])
p1 <- ggplot(idx_med, aes(k, index, colour = type)) +
  annotate("rect", xmin = 0.5, xmax = 2.5, ymin = -Inf, ymax = Inf, fill = "grey92") +
  annotate("text", x = 1.5, y = 5, label = "warnings\nonly", size = 3.8, colour = "grey35", vjust = 0) +
  annotate("text", x = 17.4, y = max(idx_med$index), label = "Feb 2026: citywide\nspike in bus-lane\ndetections",
           hjust = 0, vjust = 1, size = 3.8, colour = "grey30") +
  geom_hline(yintercept = 100, colour = "grey40") +
  geom_line(linewidth = 1.3) +
  geom_text(data = ends, aes(y = y, label = label), hjust = -0.1, size = 4.8) +
  scale_colour_manual(values = type_cols, guide = "none") +
  scale_x_continuous(breaks = c(1, 3, 6, 12, 15, 18, 24), expand = expansion(mult = c(0.02, 0.25))) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Months since cameras started (Sept 2024 routes: month 3 = Dec 2024)",
       y = "Detections per bus-mile\n(months 3-12 = 100)",
       title = "Detections per bus-mile are highest at the start and drift down after",
       subtitle = sprintf("Median across the %d routes that got cameras in Sept 2024", length(sept)),
       caption = "Bus-miles: all service on the route (MTA Bus Speeds). The number of camera-equipped buses per route is not published.") +
  theme_proj()
save_fig(p1, "q4_detections_index.png")

fy <- first_year |> mutate(pct = 100 * (ratio - 1))
p2 <- ggplot(fy, aes(pct, fct_reorder(bus_route_id, pct))) +
  geom_vline(xintercept = 0, colour = "grey40") +
  geom_point(aes(colour = pct < 0), size = 4, show.legend = FALSE) +
  scale_colour_manual(values = c(`TRUE` = "#2166ac", `FALSE` = "#b2182b")) +
  scale_x_continuous(labels = \(x) paste0(if_else(x > 0, "+", ""), x, "%")) +
  labs(x = "Detections per bus-mile, second year vs first year with fines\n(Dec 2025-Sep 2026 vs Dec 2024-Sep 2025)",
       y = NULL,
       title = sprintf("Detections per bus-mile fell on %d of %d routes in year two", sum(fy$pct < 0), nrow(fy)),
       subtitle = sprintf("Median change %+.0f%%; routes that got cameras in Sept 2024", 100 * median(first_year$ratio - 1))) +
  theme_proj(15) + theme(panel.grid.major.y = element_blank())
save_fig(p2, "q4_route_changes.png", h = 6.5)

# Repeat offenders
pv <- read_csv("data/viol_per_vehicle.csv", show_col_types = FALSE)
lorenz <- pv |>
  arrange(what, desc(n)) |>
  mutate(veh_share = cumsum(vehicles) / sum(vehicles), item_share = cumsum(n * vehicles) / sum(n * vehicles), .by = what)
top_share <- function(d, p) {
  d <- arrange(d, desc(n))
  k <- ceiling(p * sum(d$vehicles))
  take <- pmin(d$vehicles, pmax(0, k - (cumsum(d$vehicles) - d$vehicles)))
  sum(take * d$n) / sum(d$n * d$vehicles)
}
repeat_stats <- pv |>
  group_by(what) |>
  group_modify(\(d, g) tibble(vehicles = sum(d$vehicles), items = sum(d$n * d$vehicles),
                              one_only = sum(d$vehicles[d$n == 1]) / sum(d$vehicles),
                              top1 = top_share(d, 0.01), top10 = top_share(d, 0.10),
                              max = max(d$n), ten_plus = sum(d$vehicles[d$n >= 10]),
                              ten_plus_items = sum((d$n * d$vehicles)[d$n >= 10]) / sum(d$n * d$vehicles))) |>
  ungroup()
write_csv(repeat_stats, "data/q4_repeat_stats.csv")
print(repeat_stats, width = 200)

tk <- repeat_stats |> filter(what == "tickets")
lz <- lorenz |> filter(what == "tickets") |> select(veh_share, item_share) |>
  add_row(veh_share = 0, item_share = 0, .before = 1)
p3 <- ggplot(lz, aes(100 * veh_share, 100 * item_share)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey60", linetype = "dashed") +
  geom_line(colour = "#08519c", linewidth = 1.4) +
  annotate("point", x = c(1, 10), y = 100 * c(tk$top1, tk$top10), size = 3.5, colour = "#08519c") +
  annotate("text", x = c(1, 10) + 2.5, y = 100 * c(tk$top1, tk$top10),
           label = sprintf(c("Top 1%% of vehicles: %.0f%% of tickets", "Top 10%%: %.0f%%"), 100 * c(tk$top1, tk$top10)),
           hjust = 0, size = 4.8) +
  annotate("text", x = 60, y = 52, label = "if every vehicle had\nthe same number of tickets", colour = "grey45", size = 4.2, angle = 0, hjust = 0) +
  scale_x_continuous(labels = \(x) paste0(x, "%")) +
  scale_y_continuous(labels = \(x) paste0(x, "%"), limits = c(0, 100)) +
  coord_equal() +
  labs(x = "Ticketed vehicles, most-ticketed first", y = "Share of all tickets",
       title = sprintf("%.0f%% of ticketed vehicles got one ticket;\na few hundred thousand repeat vehicles get the rest", 100 * tk$one_only),
       caption = sprintf("%s tickets to %s distinct (hashed) plates. Most tickets on one plate: %d.",
                         comma(tk$items), comma(tk$vehicles), tk$max)) +
  theme_proj(15)
save_fig(p3, "q4_repeat_lorenz.png", w = 9, h = 9)

bins <- pv |> filter(what == "tickets") |>
  mutate(bin = cut(n, c(0, 1, 2, 5, 10, 25, 100, Inf), labels = c("1", "2", "3-5", "6-10", "11-25", "26-100", "100+"))) |>
  summarise(Vehicles = sum(vehicles), Tickets = sum(n * vehicles), .by = bin) |>
  mutate(across(c(Vehicles, Tickets), \(x) x / sum(x))) |>
  pivot_longer(-bin, names_to = "what", values_to = "share")
p4 <- ggplot(bins, aes(share, fct_rev(bin))) +
  geom_col(fill = "#4292c6", width = 0.7) +
  geom_text(aes(label = percent(share, accuracy = 1)), hjust = -0.15, size = 4.5) +
  facet_wrap(~ fct_rev(what), labeller = as_labeller(c(Vehicles = "Share of vehicles", Tickets = "Share of tickets"))) +
  scale_x_continuous(labels = label_percent(), expand = expansion(mult = c(0, 0.15))) +
  labs(x = NULL, y = "Tickets per vehicle",
       title = "Most plates are caught once, but repeat plates carry much of the load") +
  theme_proj(15) + theme(panel.grid.major.y = element_blank())
save_fig(p4, "q4_repeat_bins.png")
