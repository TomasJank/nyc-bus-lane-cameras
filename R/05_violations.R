source("R/00_common.R")

outcomes <- c(
  "VIOLATION ISSUED" = "Ticketed",
  "EXEMPT - COMMERCIAL UNDER 20" = "Exempt: commercial vehicle, under 20 min",
  "EXEMPT - EMERGENCY VEHICLE" = "Exempt: emergency vehicle",
  "EXEMPT - BUS/PARATRANSIT" = "Exempt: bus or paratransit",
  "EXEMPT - OTHER" = "Exempt: other",
  "DRIVER/VEHICLE INFO MISSING" = "Not processed: plate or owner info missing",
  "TECHNICAL ISSUE/OTHER" = "Not processed: technical issue or other")
outcome_cols <- c("#08519c", "#a63603", "#e6550d", "#fd8d3c", "#fdbe85", "grey45", "grey75") |>
  set_names(outcomes)
type_cols <- c("Bus lane" = "#1b9e77", "Bus stop" = "#d95f02", "Double parking" = "#7570b3")

tidy_viol <- \(d) d |>
  mutate(type = str_to_sentence(str_remove(violation_type, "MOBILE ")),
         type = recode(type, "Double parked" = "Double parking"),
         outcome = factor(outcomes[violation_status], levels = outcomes))

# Tickets are posted a month or two after the detection: from Oct 2026 on the file holds
# mostly rejections, so everything here stops at the end of Sep 2026
cutoff <- as.Date("2026-10-01")
vm_all <- read_csv("data/viol_route_month.csv", show_col_types = FALSE) |>
  mutate(month = as.Date(month)) |>
  tidy_viol()
vm <- vm_all |> filter(month < cutoff)
hd <- read_csv("data/viol_type_status_hour_dow.csv", show_col_types = FALSE) |> tidy_viol()
miss <- read_csv("data/viol_missing.csv", show_col_types = FALSE)

lag_check <- vm_all |>
  filter(month >= as.Date("2026-01-01")) |>
  summarise(detections = sum(n), ticketed = sum(n[outcome %in% "Ticketed"]) / sum(n), .by = month) |>
  arrange(month)
write_csv(lag_check, "data/q3_recent_months.csv")

total <- sum(vm$n)
q3_numbers <- list(
  all_rows = sum(vm_all$n),
  through_sep_2026 = total,
  no_status = sum(vm$n[is.na(vm$outcome)]),
  ticketed_share = sum(vm$n[vm$outcome %in% "Ticketed"]) / total,
  ticketed_share_full_file = sum(vm_all$n[vm_all$outcome %in% "Ticketed"]) / sum(vm_all$n),
  by_type = vm |> summarise(n = sum(n), .by = type) |> mutate(share = n / total),
  by_outcome = vm |> filter(!is.na(outcome)) |> summarise(n = sum(n), .by = outcome) |>
    mutate(share = n / total) |> arrange(outcome),
  ticket_rate_by_type = vm |> summarise(ticketed = sum(n[outcome %in% "Ticketed"]) / sum(n), .by = type),
  missing = miss,
  recent_months = lag_check
)
print(q3_numbers)

type_outcome <- vm |> filter(!is.na(outcome)) |> summarise(n = sum(n), .by = c(type, outcome)) |>
  mutate(share = n / sum(n), .by = type)
write_csv(type_outcome, "data/q3_type_outcome.csv")

year_outcome <- vm |> filter(!is.na(outcome)) |> mutate(year = year(month)) |>
  summarise(n = sum(n), .by = c(type, year, outcome)) |>
  mutate(share = n / sum(n), .by = c(type, year))
write_csv(year_outcome, "data/q3_year_outcome.csv")

month_ticketed <- vm |> filter(!is.na(outcome)) |>
  summarise(ticketed = sum(n[outcome == "Ticketed"]) / sum(n), n = sum(n), .by = c(type, month))
write_csv(month_ticketed, "data/q3_month_ticketed.csv")

p1 <- ggplot(type_outcome, aes(n / 1e6, fct_reorder(type, n, sum), fill = fct_rev(outcome))) +
  geom_col(width = 0.7) +
  scale_fill_manual(values = outcome_cols, breaks = unname(outcomes), guide = guide_legend(ncol = 2)) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.03))) +
  labs(x = "Camera detections, Oct 2019 to Sep 2026 (millions)", y = NULL, fill = NULL,
       title = sprintf("%.0f%% of camera detections never become a ticket", 100 * (1 - q3_numbers$ticketed_share)),
       subtitle = sprintf("%.0f%% are double parking or blocked bus stops, not bus lanes",
                          100 * sum(q3_numbers$by_type$share[q3_numbers$by_type$type != "Bus lane"])),
       caption = "Data: MTA Bus ACE Violations (kh8p-hcbm). Oct-Dec 2026 left out: tickets for those months were not posted yet.") +
  theme_proj() +
  theme(legend.position = "bottom", legend.text = element_text(size = 12), panel.grid.major.y = element_blank())
save_fig(p1, "q3_type_outcome.png", h = 6.5)

p2 <- ggplot(type_outcome |> mutate(outcome = fct_rev(outcome)), aes(share, outcome, colour = type)) +
  geom_line(aes(group = outcome), colour = "grey80", linewidth = 1.2) +
  geom_point(size = 4) +
  scale_x_continuous(labels = label_percent(), limits = c(0, NA)) +
  scale_colour_manual(values = type_cols) +
  labs(x = "Share of that type's detections", y = NULL, colour = NULL,
       title = "Double parking is ticketed least: 1 in 5 is a commercial vehicle under 20 minutes") +
  theme_proj(15) + theme(panel.grid.major.y = element_blank())
save_fig(p2, "q3_outcome_dots.png", h = 6)

mt <- month_ticketed |> filter(n >= 1000)
p3 <- ggplot(mt, aes(month, ticketed, colour = type)) +
  geom_line(linewidth = 1.1) +
  geom_text(data = mt |> filter(month == max(month), .by = type), aes(label = type),
            hjust = -0.08, size = 4.6, show.legend = FALSE) +
  annotate("text", x = as.Date("2026-04-01"), y = 0.06, label = "Apr 2026: 58% marked\n'technical issue'",
           hjust = 1.05, size = 4, colour = "grey30") +
  scale_colour_manual(values = type_cols, guide = "none") +
  scale_x_date(expand = expansion(mult = c(0.02, 0.22))) +
  scale_y_continuous(labels = label_percent(), limits = c(0, 1)) +
  labs(x = NULL, y = "Share of detections ticketed",
       title = "Ticketed share fell from about 70% in 2024 to under 50% in winter 2025-26",
       subtitle = "Monthly, months with at least 1,000 detections of that type",
       caption = "Double parking and bus stop detections began with the June 2024 expansion.") +
  theme_proj()
save_fig(p3, "q3_ticketed_by_month.png")

hdt <- hd |>
  summarise(n = sum(n), .by = c(type, hour, dow)) |>
  mutate(share = n / sum(n), day = factor(dow, 0:6, c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")),
         .by = type)
p4 <- ggplot(hdt, aes(hour, fct_rev(day), fill = share)) +
  geom_tile() +
  facet_wrap(~type, ncol = 1) +
  scale_fill_distiller(palette = "Blues", direction = 1, labels = label_percent(accuracy = 0.1)) +
  scale_x_continuous(breaks = seq(0, 21, 3), labels = c("12a", "3a", "6a", "9a", "12p", "3p", "6p", "9p"), expand = c(0, 0)) +
  labs(x = NULL, y = NULL, fill = "Share of\nthat type's\ndetections",
       title = "Bus lane detections peak at rush hour; double parking fills the working day") +
  theme_proj(15) + theme(legend.position = "right", panel.grid = element_blank())
save_fig(p4, "q3_hour_weekday.png", h = 8)

hour_out <- hd |> filter(!is.na(outcome), dow %in% 1:5) |>
  summarise(ticketed = sum(n[outcome == "Ticketed"]), n = sum(n), .by = c(type, hour)) |>
  mutate(share_of_day = n / sum(n), ticket_rate = ticketed / n, .by = type)
write_csv(hour_out, "data/q3_weekday_hour.csv")
print(hour_out |> mutate(rush = hour %in% c(7:9, 16:18)) |> summarise(share = sum(share_of_day), .by = c(type, rush)))
