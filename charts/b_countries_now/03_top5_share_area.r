# Share of world CO2 emissions: the top five emitters of today vs the rest of the world, 1850-2024.
#
# 100% stacked area chart (the user asked for this form for "Who emits the most today" on the Explore page).
# Each year, each country's annual CO2 as a share of the world total; the world total is the sum of individual
# countries (aggregates dropped), as in 01_top_x_vs_rest.r. The top five are the five largest emitters in the latest year.
# No legend: each band is labeled at the right, in its own color, at the middle of the band.
# Data: data/emissions_country_year.csv, data/country_groups.csv
# Run from the project root:  Rscript charts/b_countries_now/03_top5_share_area.r
# Saves: charts/b_countries_now/03_top5_share_area.png (static) and charts/b_countries_now/03_top5_share_area.html (interactive)
#
# Step 1: static ggplot (my-dataviz house style), saved as a PNG.
# Step 2: interactive echarts4r version. A two-handle "Period" slider at the top sets the years shown; the band labels
#         follow the last year in view.

library(tidyverse)
library(cowplot)
library(ltc)
source("charts/a_generations/echarts_helpers.r")   # loads echarts4r and htmlwidgets; save_echart()

if (!file.exists("data/emissions_country_year.csv")) {
  stop("Run this script from the project root: Rscript charts/b_countries_now/03_top5_share_area.r")
}

font    <- "sans"
caption <- "Data: PRIMAP-hist v2.2 (to 2018), OWID / Global Carbon Budget (2019-2024). CO2 only, excludes land use. Top five = largest emitters in the latest year."
hat     <- as.vector(ltc("hat"))
rest_label <- "Rest of the world"

# ---- Data ----
emissions <- read_csv("data/emissions_country_year.csv", show_col_types = FALSE)
groups    <- read_csv("data/country_groups.csv", show_col_types = FALSE)
countries <- emissions |> filter(iso_code %in% groups$iso_code[!groups$is_aggregate], !is.na(co2_mt))
last_year <- max(countries$year)

top5 <- countries |> filter(year == last_year) |> slice_max(co2_mt, n = 5) |> pull(country)
# Colors from ltc "hat", the same as the cumulative chart on the Explore page (China red, US blue, India yellow);
# no greens, since China is red. Rest of the world in grey. Stacked bottom to top in this order.
bandColors <- setNames(c(hat[c(3, 6, 1, 5, 7)], "#a3a3a3"), c(top5, rest_label))
stopifnot(identical(top5, c("China", "United States", "India", "Russia", "Japan")))   # colors above assume these five

shares <- countries |>
  mutate(band = if_else(country %in% top5, country, rest_label)) |>
  group_by(year) |>
  mutate(world = sum(co2_mt)) |>
  group_by(year, band) |>
  summarise(share = sum(co2_mt) / first(world) * 100, .groups = "drop") |>
  complete(year, band = names(bandColors), fill = list(share = 0)) |>
  mutate(band = factor(band, levels = names(bandColors)))
stopifnot(all(abs(tapply(shares$share, shares$year, sum) - 100) < 1e-6))   # every year adds up to 100%

title    <- paste0("China emits a third of the world's CO2 today")
subtitle <- paste0("Share of world annual CO2 emissions, ", min(shares$year), "-", last_year,
                   ". The five largest emitters of ", last_year, " and everyone else.")

# ---- Step 1: static ggplot ----
# ggplot stacks the first factor level on top, so the levels are reversed to put China at the bottom.
static <- shares |> mutate(band = fct_rev(band))
ends <- static |>
  filter(year == last_year) |>
  arrange(band) |>
  mutate(mid = 100 - (cumsum(share) - share / 2))   # middle of each band, counted from the top

p <- ggplot(static, aes(year, share, fill = band)) +
  geom_area(color = "white", linewidth = 0.2) +
  geom_text(data = ends, aes(x = last_year + 2, y = mid, label = band, color = band),
            hjust = 0, fontface = "bold", size = 3.4, family = font) +
  scale_fill_manual(values = bandColors) +
  scale_color_manual(values = bandColors) +
  scale_x_continuous(breaks = seq(1850, 2000, 50), expand = expansion(mult = c(0, 0.2))) +
  scale_y_continuous(expand = expansion(mult = c(0, 0)), labels = scales::label_number(suffix = "%")) +
  coord_cartesian(clip = "off") +
  labs(x = NULL, y = "Share of world CO2 emissions", title = title, subtitle = subtitle, caption = str_wrap(caption, 120)) +
  theme_minimal_hgrid(font_family = font) +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold"),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.caption = element_text(size = 8, color = "grey40", hjust = 0),
        panel.background = element_rect(fill = "white", color = NA),
        plot.background = element_rect(fill = "white", color = NA))

ggsave("charts/b_countries_now/03_top5_share_area.png", p, width = 8, height = 4.9, dpi = 300)

# ---- Step 2: interactive echarts4r ----
wide  <- shares |> mutate(share = round(share, 2)) |> pivot_wider(names_from = band, values_from = share) |> arrange(year)
years <- wide$year

# Years go on a category axis: echarts only stacks along y when x is a category (or time) axis. With two value
# axes it stacks the first numeric dimension, the years, and every band after the first slides off the chart.
e <- wide |> mutate(year = as.character(year)) |> e_charts(year)
for (b in names(bandColors)) {
  e <- e_area_(e, b, stack = "share", symbol = "none", smooth = FALSE,
               lineStyle = list(width = 0.8, color = "#ffffff"),   # thin white line between bands
               emphasis = list(disabled = TRUE))
}
# e_area_() sets its own empty areaStyle, so passing areaStyle above would be saved under a duplicate name; set it here.
e$x$opts$series <- map(e$x$opts$series, \(s) modifyList(s, list(areaStyle = list(opacity = 0.92))))
e <- e |>
  e_color(unname(bandColors)) |>
  e_x_axis(type = "category", boundaryGap = FALSE, splitLine = list(show = FALSE), axisLabel = list(color = "#555")) |>
  e_y_axis(min = 0, max = 100, interval = 20, axisLabel = list(formatter = "{value}%", color = "#555"),
           name = "Share of world CO2 emissions", nameLocation = "middle", nameGap = 48,
           nameTextStyle = list(color = "#555"), splitLine = list(lineStyle = list(color = "#e5e7eb"))) |>
  e_tooltip(trigger = "axis", formatter = JS("
    function(ps) {
      var s = '<b>' + ps[0].axisValue + '</b>';
      ps.slice().reverse().forEach(function(p) {   // top band first, as on the chart
        s += '<br>' + p.marker + p.seriesName + ': ' + Number(p.value[1]).toFixed(1) + '%';
      });
      return s;
    }")) |>
  e_legend(show = FALSE) |>
  e_toolbox(show = FALSE) |>
  e_title(title, subtitle, left = 0, top = 0, itemGap = 6,
          textStyle = list(fontSize = 20, fontWeight = 700, color = "#1f2a37"),
          subtextStyle = list(fontSize = 13.5, color = "#5b6472")) |>
  e_grid(top = 130, right = 150, bottom = 70, left = 70)
e$x$opts$graphic <- list(list(id = "caption", type = "text", left = 0, bottom = 6,
                              style = list(text = caption, fill = "#888", fontSize = 11)))

e <- e |>
  onRender("
    function(el, x, d) {
      var chart = echarts.getInstanceByDom(el);

      // ---- Period slider (two handles) under the subtitle ----
      var css = document.createElement('style');
      css.textContent = `
        .period { position: absolute; top: 70px; left: 0; z-index: 5; display: flex; align-items: center; gap: 14px;
                  font-family: Inter, system-ui, sans-serif; }
        .period-label { font-size: 11px; font-weight: 600; letter-spacing: .1em; color: #6b7280; }
        .period-track { position: relative; width: 260px; height: 24px; }
        .period-track::before { content: ''; position: absolute; left: 0; right: 0; top: 10px; height: 5px;
                                border-radius: 3px; background: #e5e7eb; }
        .period-fill { position: absolute; top: 10px; height: 5px; border-radius: 3px; background: #117B73; }
        .period input[type=range] { position: absolute; left: 0; top: 0; width: 100%; height: 24px; margin: 0;
                                    -webkit-appearance: none; appearance: none; background: none; pointer-events: none; }
        .period input[type=range]::-webkit-slider-thumb { -webkit-appearance: none; pointer-events: auto; cursor: pointer;
                                    width: 18px; height: 18px; border-radius: 50%; background: #117B73;
                                    border: 3px solid #fff; box-shadow: 0 1px 4px rgba(0, 0, 0, 0.35); }
        .period input[type=range]::-moz-range-thumb { pointer-events: auto; cursor: pointer; width: 14px; height: 14px;
                                    border-radius: 50%; background: #117B73; border: 3px solid #fff;
                                    box-shadow: 0 1px 4px rgba(0, 0, 0, 0.35); }
        .period input[type=range]:focus-visible { outline: none; }
        .period input[type=range]:focus-visible::-webkit-slider-thumb { outline: 3px solid #A9C9B8; }
        .period-years { font-size: 17px; font-weight: 700; color: #1f2a37; min-width: 92px; }
      `;
      document.head.appendChild(css);
      el.style.position = 'relative';

      var box = document.createElement('div'); box.className = 'period';
      var lab = document.createElement('span'); lab.className = 'period-label'; lab.textContent = 'PERIOD';
      var track = document.createElement('div'); track.className = 'period-track';
      var fill = document.createElement('div'); fill.className = 'period-fill';
      var lo = document.createElement('input'), hi = document.createElement('input');
      [lo, hi].forEach(function(r) { r.type = 'range'; r.min = 0; r.max = d.years.length - 1; r.step = 1; });
      lo.value = 0; hi.value = d.years.length - 1;
      lo.setAttribute('aria-label', 'First year'); hi.setAttribute('aria-label', 'Last year');
      var out = document.createElement('span'); out.className = 'period-years';
      track.appendChild(fill); track.appendChild(lo); track.appendChild(hi);
      box.appendChild(lab); box.appendChild(track); box.appendChild(out);
      el.appendChild(box);

      // ---- Band labels at the right, in each band's color, at the middle of the band in the last year shown ----
      function placeLabels() {
        var i = +hi.value, base = 0, items = [];   // i: index of the last year shown (category axis)
        var xr = chart.convertToPixel({gridIndex: 0}, [i, 0])[0] + 10;
        d.bands.forEach(function(b, k) {
          var v = d.values[k][i];
          items.push({k: k, y: chart.convertToPixel({gridIndex: 0}, [i, base + v / 2])[1]});
          base += v;
        });
        // keep labels at least 16 px apart (thin bands sit close together), working down from the top
        items.sort(function(a, b) { return a.y - b.y; });
        for (var j = 1; j < items.length; j++) items[j].y = Math.max(items[j].y, items[j - 1].y + 16);
        chart.setOption({graphic: items.map(function(it) {
          return {id: 'lab' + it.k, type: 'text', x: xr, y: it.y, silent: true,
                  style: {text: d.bands[it.k], fill: d.colors[it.k], font: '700 13px Inter, system-ui, sans-serif',
                          textVerticalAlign: 'middle'}};
        })});
      }

      function update() {
        if (+lo.value > +hi.value - 1) {   // keep at least two years between the handles
          if (this === lo) lo.value = +hi.value - 1; else hi.value = +lo.value + 1;
        }
        var a = +lo.value, b = +hi.value, n = d.years.length - 1;
        fill.style.left = (a / n * 100) + '%'; fill.style.width = ((b - a) / n * 100) + '%';
        out.textContent = d.years[a] + '\\u2013' + d.years[b];
        chart.setOption({xAxis: [{min: a, max: b}]});   // category axis: min and max are year indexes
      }
      lo.addEventListener('input', update);
      hi.addEventListener('input', update);
      // Place the labels after each render in which the chart size or the years changed (the widget can change size
      // after it first draws). Placing them renders again, with the same key, so this stops there.
      var lastKey = '';
      chart.on('finished', function() {
        var key = chart.getWidth() + 'x' + chart.getHeight() + ':' + lo.value + '-' + hi.value;
        if (key !== lastKey) { lastKey = key; placeLabels(); }
      });
      update();
    }
  ", data = list(
    years  = years,
    bands  = names(bandColors),
    colors = unname(bandColors),
    values = map(names(bandColors), \(b) wide[[b]])
  ))

save_echart(e, "charts/b_countries_now/03_top5_share_area.html")
