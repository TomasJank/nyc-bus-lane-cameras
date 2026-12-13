source("R/00_common.R")

dir.create("figs/talk", showWarnings = FALSE)

cam_col <- "#2166ac"
mta_col <- "#b2182b"
pct <- \(x) paste0(if_else(x > 0, "+", ""), x, "%")

theme_talk <- function() {
  theme_proj(20) +
    theme(plot.subtitle = element_text(colour = "grey25", size = rel(0.85)),
          plot.caption = element_text(size = rel(0.55)),
          axis.title = element_text(size = rel(0.85)))
}
save_talk <- function(p, file) {
  ggsave(file.path("figs/talk", file), p, width = 11, height = 5.6, dpi = 200, device = ragg::agg_png, bg = "white")
}
mta_line <- function(y) {
  list(geom_vline(xintercept = 5, colour = mta_col, linetype = "dashed", linewidth = 0.9),
       annotate("text", x = 5.25, y = y, label = "MTA figure for\nbus lanes: +5%", hjust = 0, vjust = 1, colour = mta_col, size = 5.6, lineheight = 0.9))
}

# t1: one dot per camera route
routes <- read_csv("data/q1_route_did.csv", show_col_types = FALSE) |> filter(str_starts(spec, "Main"))
q1 <- read_csv("data/q1_summary.csv", show_col_types = FALSE) |> slice(1)
ends <- routes |> filter(rank(diff) <= 2 | rank(-diff) <= 2)

t1 <- ggplot(routes, aes(diff, fct_reorder(route_id, diff))) +
  geom_vline(xintercept = 0, colour = "grey40") +
  mta_line(y = 30) +
  geom_point(size = 3.4, colour = cam_col) +
  geom_text(data = filter(ends, diff > 0), aes(label = route_id), hjust = -0.45, size = 5.2, colour = "grey30") +
  geom_text(data = filter(ends, diff < 0), aes(label = route_id), hjust = 1.45, size = 5.2, colour = "grey30") +
  scale_x_continuous(labels = pct, breaks = c(-5, 0, 5), limits = c(-9, 10)) +
  scale_y_discrete(expand = expansion(add = 1.5)) +
  labs(x = "Change in rush-hour speed, year after vs year before cameras,\nminus the change on comparison routes",
       y = sprintf("%d camera routes, sorted", nrow(routes)),
       title = "Whole routes barely moved after cameras arrived",
       subtitle = sprintf("Median route %+.1f%%; %d of %d routes within 2%% either way",
                          q1$median, sum(abs(routes$diff) < 2), nrow(routes)),
       caption = "Data: MTA Bus Speeds, MTA camera-enforced routes. Weekday rush hour.") +
  theme_talk() +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())
save_talk(t1, "t1_routes.png")

# t2: bus-lane segments
classes <- c("Mostly bus lane", "Partial lane", "Little or no lane")
q2 <- read_csv("data/q2_summary.csv", show_col_types = FALSE) |>
  filter(str_starts(spec, "Main")) |>
  mutate(class = factor(class, rev(classes)),
         label = sprintf("%d segments, %d routes", segments, routes))

t2 <- ggplot(q2, aes(median, class)) +
  geom_vline(xintercept = 0, colour = "grey40") +
  mta_line(y = 3.45) +
  geom_point(size = 7, colour = cam_col) +
  geom_text(aes(label = sprintf("%+.1f%%", median), hjust = if_else(median < 0, 1.35, -0.35)),
            size = 6.5, colour = cam_col, fontface = "bold") +
  geom_text(aes(x = 1.75, label = label), hjust = 0, size = 5, colour = "grey35") +
  scale_x_continuous(labels = pct, breaks = c(-2, 0, 2, 5), limits = c(-2.5, 7.5)) +
  scale_y_discrete(expand = expansion(add = 0.6)) +
  labs(x = "Change in rush-hour speed on camera-route segments,\nminus the change on comparison segments with the same lane status",
       y = NULL,
       title = "Even inside bus lanes, no speed-up shows up",
       subtitle = "Segments between major stops, year after vs year before cameras, outside the pricing zone",
       caption = "Data: MTA segment speeds, NYC DOT bus lane map. Median across segments.") +
  theme_talk() +
  theme(panel.grid.major = element_blank(), axis.text.y = element_text(size = rel(1.05), colour = "grey15"))
save_talk(t2, "t2_lanes.png")

# t3: what the detections turn into
collapse <- c("Ticketed" = "Ticketed",
              "Exempt: commercial vehicle, under 20 min" = "Exempt: commercial vehicle under 20 minutes",
              "Exempt: emergency vehicle" = "Exempt: other", "Exempt: bus or paratransit" = "Exempt: other",
              "Exempt: other" = "Exempt: other",
              "Not processed: plate or owner info missing" = "Not processed",
              "Not processed: technical issue or other" = "Not processed")
four <- c("Ticketed", "Exempt: commercial vehicle under 20 minutes", "Exempt: other", "Not processed")
four_cols <- set_names(c(cam_col, "#e08214", "#fdb863", "grey70"), four)

det <- read_csv("data/q3_type_outcome.csv", show_col_types = FALSE) |>
  mutate(outcome = factor(collapse[outcome], four)) |>
  summarise(n = sum(n), .by = c(type, outcome))
tot <- sum(det$n)
not_ticketed <- sum(det$n[det$outcome != "Ticketed"]) / tot
not_lane <- sum(det$n[det$type != "Bus lane"]) / tot
bar_totals <- det |> summarise(ticketed = sum(n[outcome == "Ticketed"]) / sum(n), n = sum(n), .by = type)

t3 <- ggplot(det, aes(n / 1e6, fct_reorder(type, n, sum), fill = fct_rev(outcome))) +
  geom_col(width = 0.68) +
  geom_text(data = bar_totals, aes(n / 1e6, type, label = sprintf("%.1f million", n / 1e6)),
            inherit.aes = FALSE, hjust = -0.1, size = 5.4, colour = "grey30") +
  geom_text(data = bar_totals, aes(0.05, type, label = sprintf("%.0f%% ticketed", 100 * ticketed)),
            inherit.aes = FALSE, hjust = 0, size = 5.4, colour = "white", fontface = "bold") +
  scale_fill_manual(values = four_cols, breaks = four, guide = guide_legend(nrow = 2)) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.22)), breaks = 0:3) +
  labs(x = "Camera detections, Oct 2019 to Sep 2026 (millions)", y = NULL, fill = NULL,
       title = sprintf("%.0f%% of detections never become a ticket; %.0f%% are not in bus lanes",
                       100 * not_ticketed, 100 * not_lane),
       caption = "Data: MTA Bus ACE Violations, 7.4 million detections. Later months left out: tickets not yet posted.") +
  theme_talk() +
  theme(legend.position = "top", legend.location = "plot", legend.justification = "left", legend.text = element_text(size = rel(0.75)),
        panel.grid.major = element_blank(), axis.text.y = element_text(size = rel(1.05), colour = "grey15"))
save_talk(t3, "t3_detections.png")
