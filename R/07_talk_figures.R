source("R/00_common.R")

dir.create("figs/talk", showWarnings = FALSE)

ink <- "#000000"
ink2 <- "#55595E"
rule <- "#D9DBDD"
cam_col <- "#0039A6"
mta_col <- "#A8322D"
font <- "Helvetica Neue"
pct <- \(x) paste0(if_else(x > 0, "+", ""), x, "%")

theme_talk <- function() {
  theme_minimal(18, base_family = font) +
    theme(text = element_text(colour = ink),
          axis.text = element_text(colour = ink2, size = rel(0.85)),
          axis.title = element_text(colour = ink2, size = rel(0.8)),
          axis.title.x = element_text(hjust = 0, margin = margin(t = 10)),
          axis.ticks.x = element_line(colour = rule, linewidth = 0.4),
          axis.ticks.length.x = unit(6, "pt"),
          panel.grid = element_blank(),
          plot.margin = margin(6, 12, 6, 0))
}
save_talk <- function(p, file, h) {
  ggsave(file.path("figs/talk", file), p, width = 11.2, height = h, dpi = 300, device = ragg::agg_png, bg = "white")
}
# t1 and t2 share this axis so the two charts read as a pair
x_change <- function() scale_x_continuous(labels = pct, breaks = c(-5, 0, 5), limits = c(-9, 10), expand = expansion(0))
reference_lines <- function(y) {
  list(geom_vline(xintercept = 0, colour = ink, linewidth = 0.5),
       geom_vline(xintercept = 5, colour = mta_col, linetype = "22", linewidth = 1),
       annotate("text", x = 5.25, y = y, label = "MTA figure for\nbus lanes: +5%", hjust = 0, vjust = 1,
                family = font, colour = ink, size = 16, size.unit = "pt", lineheight = 0.95))
}

# t1: one dot per camera route
routes <- read_csv("data/q1_route_did.csv", show_col_types = FALSE) |> filter(str_starts(spec, "Main"))
ends <- routes |> filter(rank(diff) <= 2 | rank(-diff) <= 2)

t1 <- ggplot(routes, aes(diff, fct_reorder(route_id, diff))) +
  reference_lines(y = 30) +
  annotate("text", x = -0.3, y = nrow(routes), label = "Zero: changed as much as\nroutes without cameras", hjust = 1, vjust = 1,
           family = font, colour = ink2, size = 15, size.unit = "pt", lineheight = 0.95) +
  geom_point(size = 4, shape = 21, fill = cam_col, colour = "white", stroke = 0.7) +
  geom_text(data = filter(ends, diff > 0), aes(label = route_id), nudge_x = 0.3, hjust = 0, family = font, size = 15, size.unit = "pt") +
  geom_text(data = filter(ends, diff < 0), aes(label = route_id), nudge_x = -0.3, hjust = 1, family = font, size = 15, size.unit = "pt") +
  x_change() +
  scale_y_discrete(expand = expansion(add = 1.5)) +
  labs(x = "Change in rush-hour speed, year after vs year before cameras,\nminus the change on comparison routes", y = NULL) +
  theme_talk() +
  theme(axis.text.y = element_blank())
save_talk(t1, "t1_routes.png", 4.4)

# t2: bus-lane segments
classes <- c("Mostly bus lane", "Partial lane", "Little or no lane")
q2 <- read_csv("data/q2_summary.csv", show_col_types = FALSE) |>
  filter(str_starts(spec, "Main")) |>
  mutate(class = factor(class, rev(classes)),
         label = sprintf("%d segments, %d routes", segments, routes))

t2 <- ggplot(q2, aes(median, class)) +
  reference_lines(y = 3.45) +
  geom_point(size = 6.5, shape = 21, fill = cam_col, colour = "white", stroke = 0.7) +
  geom_text(aes(label = sprintf("%+.1f%%", median), hjust = if_else(median < 0, 1.4, -0.4)),
            family = font, size = 17, size.unit = "pt") +
  geom_text(aes(x = -9, label = class), hjust = 0, vjust = -0.15, family = font, size = 17, size.unit = "pt") +
  geom_text(aes(x = -9, label = label), hjust = 0, vjust = 1.25, family = font, colour = ink2, size = 14, size.unit = "pt") +
  x_change() +
  scale_y_discrete(expand = expansion(add = 0.55)) +
  labs(x = "Median change in rush-hour speed on camera-route segments,\nminus the change on comparison segments with the same lane status", y = NULL) +
  theme_talk() +
  theme(axis.text.y = element_blank())
save_talk(t2, "t2_lanes.png", 4.4)

# t3: what the detections turn into
collapse <- c("Ticketed" = "Ticketed",
              "Exempt: commercial vehicle, under 20 min" = "Exempt: commercial vehicle under 20 minutes",
              "Exempt: emergency vehicle" = "Exempt: other", "Exempt: bus or paratransit" = "Exempt: other",
              "Exempt: other" = "Exempt: other",
              "Not processed: plate or owner info missing" = "Not processed",
              "Not processed: technical issue or other" = "Not processed")
four <- c("Ticketed", "Exempt: commercial vehicle under 20 minutes", "Exempt: other", "Not processed")
# Adjacent segments stay distinguishable under the common color-vision deficiencies
four_cols <- set_names(c(cam_col, "#E8A200", "#B35C0B", "#9A9EA3"), four)

det <- read_csv("data/q3_type_outcome.csv", show_col_types = FALSE) |>
  mutate(outcome = factor(collapse[outcome], four)) |>
  summarise(n = sum(n), .by = c(type, outcome))
bar_totals <- det |> summarise(ticketed = sum(n[outcome == "Ticketed"]) / sum(n), n = sum(n), .by = type)

t3 <- ggplot(det, aes(n / 1e6, fct_reorder(type, n, sum), fill = fct_rev(outcome))) +
  geom_col(width = 0.66, colour = "white", linewidth = 0.8) +
  geom_text(data = bar_totals, aes(n / 1e6, type, label = sprintf("%.1f million", n / 1e6)),
            inherit.aes = FALSE, hjust = -0.08, family = font, size = 16, size.unit = "pt") +
  geom_text(data = bar_totals, aes(0.06, type, label = sprintf("%.0f%% ticketed", 100 * ticketed)),
            inherit.aes = FALSE, hjust = 0, family = font, fontface = "bold", size = 16, size.unit = "pt", colour = "white") +
  scale_fill_manual(values = four_cols, breaks = four) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2)), breaks = 0:3) +
  labs(x = "Detections (millions)", y = NULL, fill = NULL) +
  theme_talk() +
  theme(legend.position = "top", legend.location = "plot", legend.justification = "left",
        legend.text = element_text(size = rel(0.8), margin = margin(r = 18, l = 6)),
        legend.key.size = unit(16, "pt"), legend.margin = margin(0, 0, 8, 0),
        axis.text.y = element_text(colour = ink, size = rel(1)))
save_talk(t3, "t3_detections.png", 3.9)
