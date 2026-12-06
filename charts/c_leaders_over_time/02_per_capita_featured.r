# Per capita CO2 for Qatar, Australia, Germany, Brazil, Indonesia, Canada, Nigeria.
#
# Line chart of the real yearly values, 1950 to 2024 (population data before 1950 is sparser and less reliable).
# Per capita column (co2_per_capita, tonnes of CO2 per person) from the master table; nothing is smoothed.
# Data: data/emissions_country_year.csv
# Run from the project root:  Rscript charts/c_leaders_over_time/02_per_capita_featured.r
# Saves: charts/c_leaders_over_time/02_per_capita_featured.png (static) and charts/c_leaders_over_time/02_per_capita_featured.html (interactive)
#
# Step 1: static ggplot (my-dataviz house style), saved as a PNG.
# Step 2: interactive echarts4r version of the same chart, saved as standalone HTML.
#         Hover shows each country's value for the year; a year slider under the chart narrows the range.

library(tidyverse)
library(cowplot)
library(ltc)
library(ggrepel)
source("charts/a_generations/echarts_helpers.r")   # loads echarts4r and htmlwidgets; save_echart()

font     <- "sans"
caption  <- "Data: PRIMAP-hist v2.2, Global Carbon Budget, OWID, World Bank. CO2 only, excludes land use."
hat      <- as.vector(ltc("hat"))
featured <- c("Qatar", "Australia", "Canada", "Germany", "Indonesia", "Brazil", "Nigeria")   # highest to lowest in 2024
countryColors <- setNames(hat[c(3, 1, 2, 6, 7, 9, 8)], featured)
START <- 1950

d <- read_csv("data/emissions_country_year.csv", show_col_types = FALSE) |>
  filter(country %in% featured, year >= START) |>
  transmute(country = factor(country, levels = featured), year, t = co2_per_capita)
last_year <- max(d$year)

# ---- Step 1: static ggplot ----
ends <- filter(d, year == last_year)

p <- ggplot(d, aes(year, t, color = country)) +
  geom_line(linewidth = 1) +
  geom_text_repel(data = ends, aes(label = country), hjust = 0, direction = "y", nudge_x = 1,
                  size = 4, family = font, segment.color = NA) +
  scale_color_manual(values = countryColors) +
  scale_x_continuous(breaks = seq(1950, 2000, 25), expand = expansion(mult = c(0.01, 0.2))) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "CO2 per person (tonnes per year)",
       title = paste0("CO2 emissions per person, ", START, " to ", last_year),
       caption = caption) +
  theme_minimal_hgrid(font_family = font) +
  theme(legend.position = "none",
        plot.title.position = "plot",
        plot.caption.position = "plot",
        panel.background = element_rect(fill = "white", color = NA),
        plot.background = element_rect(fill = "white", color = NA))

ggsave("charts/c_leaders_over_time/02_per_capita_featured.png", p, width = 8, height = 5, dpi = 300)

# ---- Step 2: interactive echarts4r ----
wide <- d |> mutate(t = round(t, 2)) |> pivot_wider(names_from = country, values_from = t)

e <- wide |>
  e_charts(year)
for (cn in featured) {
  e <- e_line_(e, cn, symbol = "none", lineStyle = list(width = 3),
               endLabel = list(show = TRUE, formatter = "{a}", fontSize = 14),
               labelLayout = list(moveOverlap = "shiftY"))
}
e <- e |>
  e_color(unname(countryColors)) |>
  e_x_axis(type = "value", min = START, max = last_year, splitLine = list(show = FALSE),
           axisLabel = list(formatter = JS("function(v) { return String(v); }"), showMaxLabel = FALSE), interval = 10) |>
  e_y_axis(name = "CO2 per person (tonnes per year)", nameLocation = "middle", nameGap = 45, min = 0) |>
  e_datazoom(type = "slider", x_index = 0, toolbox = FALSE, bottom = 30,
              # same look as the other sliders: light track, teal fill, white handle with a teal ring
              borderColor = "#CFE0D6", backgroundColor = "#F3F7F4", fillerColor = "rgba(17,123,115,0.18)",
              handleStyle = list(color = "#fff", borderColor = "#117B73", borderWidth = 3),
              moveHandleStyle = list(color = "#117B73"), textStyle = list(color = "#173E38", fontWeight = 600)) |>
  e_tooltip(trigger = "axis") |>
  e_legend(show = FALSE) |>
  e_toolbox(show = FALSE) |>
  e_title(paste0("CO2 emissions per person, ", START, " to ", last_year), left = 0) |>
  e_grid(top = 80, right = 120, bottom = 100, left = 70)
e$x$opts$graphic <- list(type = "text", left = 0, bottom = 6,
                         style = list(text = caption, fill = "#888", fontSize = 11))

save_echart(add_download(e, "per_capita_co2_leaders"), "charts/c_leaders_over_time/02_per_capita_featured.html")
