library(tidyverse)
library(scales)

mi <- function(d) year(d) * 12 + month(d) - 1
mi_date <- function(m) make_date(m %/% 12, m %% 12 + 1, 1)

# Route names in the camera table do not always match the speed and segment data.
# M14 SBS runs as two branches (M14A+, M14D+); SIM1/SIM1C is one row for two routes.
split_ids <- list("M14+" = c("M14A+", "M14D+"), "SIM1/SIM1C" = c("SIM1", "SIM1C"))

camera_routes <- function() {
  read_csv("data/routes.csv", show_col_types = FALSE) |>
    mutate(start = as.Date(implementation_date),
           route_id = map(route, \(r) split_ids[[r]] %||% r)) |>
    unnest(route_id) |>
    mutate(local_sibling = str_remove(route_id, "\\+$"))
}

theme_proj <- function(base = 16) {
  theme_minimal(base) +
    theme(plot.title = element_text(face = "bold", size = rel(1.05)),
          plot.title.position = "plot",
          plot.caption = element_text(colour = "grey40", size = rel(0.65), hjust = 0),
          plot.caption.position = "plot",
          panel.grid.minor = element_blank(),
          legend.position = "top")
}

save_fig <- function(p, file, w = 10, h = 6) {
  ggsave(file.path("figs", file), p, width = w, height = h, dpi = 150, device = ragg::agg_png, bg = "white")
}

boot_median <- function(x, reps = 2000) {
  set.seed(5702)
  meds <- replicate(reps, median(sample(x, replace = TRUE)))
  tibble(median = median(x), lo = quantile(meds, 0.025), hi = quantile(meds, 0.975), n = length(x))
}

pal_change <- c(neg = "#b2182b", pos = "#2166ac")
