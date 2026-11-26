# Top X emitters vs the rest of the world.
#
# Horizontal bar chart of share of the world total, with annual and cumulative versions. Rest = world minus the top X. X is fixed at 10 for the static version.
# Data: data/emissions_country_year.csv, data/country_groups.csv (drop aggregates)
# Run from the project root:  Rscript charts/b_countries_now/01_top_x_vs_rest.r
# Saves: charts/b_countries_now/01_top_x_vs_rest.png (static) and charts/b_countries_now/01_top_x_vs_rest.html (interactive)
#
# Step 1: static ggplot (my-dataviz house style), saved as a PNG.
# Step 2: interactive echarts4r version of the same chart, saved as standalone HTML.
#         The selector for X and the pick-your-countries input need Quarto OJS; echarts only handles the hover and the annual/cumulative dropdown.

library(tidyverse)
library(cowplot)
library(echarts4r)
source("charts/a_generations/echarts_helpers.r")   # save_echart(): Inter font, self-contained HTML

# Paths are relative to the project root, so fail early with a clear message if run from somewhere else.
if (!file.exists("data/emissions_country_year.csv")) {
  stop("Run this script from the project root: Rscript charts/b_countries_now/01_top_x_vs_rest.r")
}

# ---- Step 1: static ggplot ----

# Read the data. Columns used: iso_code, country, year, co2_mt (annual), co2_cum (cumulative since 1850).
emissions <- read_csv("data/emissions_country_year.csv", show_col_types = FALSE)
groups    <- read_csv("data/country_groups.csv", show_col_types = FALSE)

# Keep individual countries only: drop World, continents/regions and income groups.
country_codes <- groups |> filter(!is_aggregate) |> pull(iso_code)
countries <- emissions |> filter(iso_code %in% country_codes)

# Most recent year in the data.
latest_year <- max(countries$year)

# The world total is the sum of the countries (as the data README describes).
# Summing only countries means nothing is double-counted.
top_n <- 10

# One function builds the data for either chart:
#   value_col = the column to rank and share (annual: co2_mt, cumulative: co2_cum)
# The top 10 is chosen separately for each chart, then "Rest of World" = world - top 10.
make_shares <- function(value_col) {
  latest <- countries |>
    filter(year == latest_year) |>
    transmute(country, value = .data[[value_col]]) |>
    filter(!is.na(value))

  world_total <- sum(latest$value)

  top <- latest |>
    slice_max(value, n = top_n) |>
    mutate(share = value / world_total * 100)

  rest <- tibble(
    country = "Rest of World",
    value   = world_total - sum(top$value),
    share   = value / world_total * 100
  )

  bind_rows(top, rest) |>
    mutate(country = factor(country, levels = country))  # keep order: biggest first, Rest last
}

# Cumulative emissions are already a running total, so the latest year's value is the 1850-to-now total.
annual     <- make_shares("co2_mt")
cumulative <- make_shares("co2_cum")

# Check: each chart should add up to 100%.
stopifnot(abs(sum(annual$share) - 100) < 0.01, abs(sum(cumulative$share) - 100) < 0.01)

# One colour for countries, grey for Rest of World.
bar_colors <- c("#1f6f8b", "#9a9a9a")

# One function draws either chart so both look identical.
make_chart <- function(df, title, subtitle) {
  df |>
    mutate(group = if_else(country == "Rest of World", "rest", "top")) |>
    ggplot(aes(x = country, y = share, fill = group)) +
    geom_col(width = 0.75, show.legend = FALSE) +
    geom_text(aes(label = sprintf("%.1f%%", share)), hjust = -0.2, size = 3) +
    scale_fill_manual(values = c(top = bar_colors[1], rest = bar_colors[2])) +
    scale_x_discrete(limits = rev) +   # biggest at the top, Rest of World last
    scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
    coord_flip() +
    labs(title = title, subtitle = subtitle, x = NULL, y = "Share of world CO\u2082 (%)") +
    theme_minimal_vgrid(font_size = 10) +
    theme(plot.title.position = "plot")
}

p_annual <- make_chart(annual,
  paste0("Annual CO\u2082 emissions, ", latest_year),
  "Top 10 emitters vs the rest of the world")
p_cumulative <- make_chart(cumulative,
  paste0("Cumulative CO\u2082 emissions, 1850\u2013", latest_year),
  "Top 10 emitters vs the rest of the world")

# Put the two charts side by side.
final <- plot_grid(p_annual, p_cumulative, ncol = 2, align = "h")

ggsave("charts/b_countries_now/01_top_x_vs_rest.png", final, width = 8, height = 5, bg = "white")

# ---- Step 2: interactive echarts4r ----
# Same two charts (annual and cumulative, top 10 vs Rest of World), one at a time, chosen from a dropdown.
# Hover shows the country, its share and its emissions in Mt CO2. The data above is reused as is.
# A little JavaScript (onRender) adds the styled dropdown and the Download PNG button, the same look as 02_choropleth.r.

# Bars for one chart: share (%) as the value, Mt CO2 for the tooltip, teal for countries and grey for Rest of World.
bar_data <- function(df) {
  pmap(df, \(country, value, share) list(
    value = round(share, 4), mt = round(value),   # 4 decimals, so the 1-decimal label rounds like the static chart
    itemStyle = list(color = if (country == "Rest of World") bar_colors[2] else bar_colors[1])
  ))
}

payload <- list(
  labels = c("Annual emissions", "Cumulative emissions (1850–)"),
  titles = c(paste0("Annual CO₂ emissions, ", latest_year),
             paste0("Cumulative CO₂ emissions, 1850–", latest_year)),
  cats   = list(as.character(annual$country), as.character(cumulative$country)),
  bars   = list(bar_data(annual), bar_data(cumulative)),
  # Axis maximum: headroom for the % labels, rounded up to a whole 5% so the last tick is a round number.
  xmax   = ceiling(c(max(annual$share), max(cumulative$share)) * 1.15 / 5) * 5
)

p_int <- e_charts()
# Options are set directly: the chart is redrawn from the payload when the dropdown changes.
p_int$x$opts <- list(
  # Title and subtitle top left. The controls sit on their own row below them (see .ctl-top), so they never cover the title.
  title = list(text = payload$titles[1], subtext = "Top 10 emitters vs the rest of the world",
               left = 20, top = 12, itemGap = 8,
               textStyle = list(fontSize = 22, fontWeight = 700, color = "#1f2a37"),
               subtextStyle = list(fontSize = 14, color = "#5b6472")),
  grid = list(top = 160, bottom = 90, left = 130, right = 60),
  # Countries on the y axis, biggest at the top.
  yAxis = list(type = "category", data = payload$cats[[1]], inverse = TRUE,
               axisTick = list(show = FALSE), axisLine = list(show = FALSE),
               axisLabel = list(fontSize = 13, color = "#333333")),
  xAxis = list(type = "value", min = 0, max = payload$xmax[1], interval = 5,   # ticks every 5%, as xmax is a multiple of 5
               name = "Share of world CO₂ (%)", nameLocation = "middle", nameGap = 32,
               nameTextStyle = list(fontSize = 12, color = "#44546a"),
               axisLabel = list(formatter = "{value}%", color = "#44546a"),
               splitLine = list(lineStyle = list(color = "#e5e7eb"))),
  tooltip = list(trigger = "item", textStyle = list(fontSize = 14), formatter = JS("
    function(p) {
      return '<b>' + p.name + '</b><br>' + p.value.toFixed(1) + '% of world CO\\u2082<br>' +
             p.data.mt.toLocaleString() + ' Mt CO\\u2082';
    }")),
  series = list(list(
    type = "bar", data = payload$bars[[1]], barCategoryGap = "25%",
    label = list(show = TRUE, position = "right", fontSize = 12, color = "#333333",
                 formatter = JS("function(p) { return p.value.toFixed(1) + '%'; }"))
  )),
  # Source note under the axis title, starting at the left edge of the chart.
  graphic = list(list(type = "text", left = 20, bottom = 12,
                      style = list(text = "Source: PRIMAP-hist v2.2 (to 2018), OWID / Global Carbon Budget (2019–2024).",
                                   fill = "#666666", fontSize = 11))),
  backgroundColor = "#ffffff"
)

p_int <- p_int |>
  onRender("
    function(el, x, d) {
      var chart = echarts.getInstanceByDom(el);
      var css = document.createElement('style');
      css.textContent = `
        .ctl { font-family: Inter, system-ui, sans-serif; color: #1e3a5f; }
        .ctl-top { position: absolute; top: 74px; left: 20px; z-index: 5; display: flex; flex-wrap: wrap;
                   justify-content: flex-start; align-items: flex-end; gap: 10px; max-width: calc(100% - 40px); }
        .ctl-label { display: block; font-size: 13px; font-weight: 600; margin: 0 0 5px 4px; }
        .sel-wrap { position: relative; }
        .sel-wrap::after { content: '\\u25BE'; position: absolute; right: 14px; top: 50%; transform: translateY(-50%);
                           color: #2b6cb0; font-size: 18px; pointer-events: none; }
        .ctl select { appearance: none; -webkit-appearance: none; font: 600 16px Inter, system-ui, sans-serif; color: #1e3a5f;
                      padding: 10px 40px 10px 16px; min-width: 250px; height: 46px; background: #f2f7fd;
                      border: 2px solid #2b6cb0; border-radius: 14px; box-shadow: 0 2px 6px rgba(43, 108, 176, 0.18);
                      cursor: pointer; transition: box-shadow .15s, background .15s; }
        .ctl select:hover { background: #e6f0fb; box-shadow: 0 3px 10px rgba(43, 108, 176, 0.3); }
        .ctl select:focus-visible, .ctl button:focus-visible { outline: 3px solid #93c5fd; outline-offset: 2px; }
        .ctl button { font: 700 15px Inter, system-ui, sans-serif; height: 46px; padding: 0 16px; color: #fff;
                      background: #2b6cb0; border: 0; border-radius: 12px; cursor: pointer;
                      box-shadow: 0 2px 6px rgba(43, 108, 176, 0.35); transition: background .15s, transform .05s; }
        .ctl button:hover { background: #1e4e8c; }
        .ctl button:active { transform: translateY(1px); }
      `;
      document.head.appendChild(css);
      el.style.position = 'relative';

      function make(tag, cls, text) {
        var n = document.createElement(tag);
        if (cls) n.className = cls;
        if (text) n.textContent = text;
        return n;
      }

      // Under the title: chart dropdown and download button.
      var top = make('div', 'ctl ctl-top');
      var box = make('div');
      var label = make('label', 'ctl-label', 'Select what you want to view:');
      var wrap = make('div', 'sel-wrap');
      var sel = make('select');
      label.htmlFor = sel.id = 'chart-select';
      d.labels.forEach(function(l, i) { var o = document.createElement('option'); o.value = i; o.text = l; sel.appendChild(o); });
      wrap.appendChild(sel); box.appendChild(label); box.appendChild(wrap);
      var dl = make('button', '', '\\u2193  Download PNG'); dl.title = 'Download the chart as a PNG image';
      top.appendChild(box); top.appendChild(dl);
      el.appendChild(top);

      // Show one chart: its bars, title, country order and axis range.
      sel.addEventListener('change', function() {
        var i = +sel.value;
        chart.setOption({title: {text: d.titles[i]}, yAxis: {data: d.cats[i]}, xAxis: {max: d.xmax[i]},
                         series: [{data: d.bars[i]}]});
      });

      dl.addEventListener('click', function() {
        var i = +sel.value, a = document.createElement('a');
        a.href = chart.getDataURL({type: 'png', pixelRatio: 2, backgroundColor: '#fff'});
        a.download = 'top10_vs_rest_' + (i === 0 ? 'annual' : 'cumulative') + '.png';
        a.click();
      });
    }
  ", data = payload)

# save_echart() (charts/a_generations/echarts_helpers.r) adds the Inter font and saves one self-contained HTML file.
save_echart(p_int, "charts/b_countries_now/01_top_x_vs_rest.html")
