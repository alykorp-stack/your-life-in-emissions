# World CO2 emissions: the top four emitters of today and the UK vs the rest of the world, 1850-2024.
#
# Stacked area chart for "Who emits the most today" on the Explore page, with two scales:
#   Amount (default): each band's annual CO2 in Gt, so the growth of the world total stays visible
#                     (it grew about 170x from 1850 to 2024).
#   Share:            each band's share of the world total (100% stacked). On its own this view hides that growth,
#                     which is why the chart opens on Amount.
# The world total is the sum of individual countries (aggregates dropped), as in 01_top_x_vs_rest.r.
# The top four are the four largest emitters in the latest year; the UK is added as the largest emitter of the 1800s.
# No legend: each band is labeled at the right, in its own color, at the middle of the band.
# Data: data/emissions_country_year.csv, data/country_groups.csv
# Run from the project root:  Rscript charts/b_countries_now/03_top5_share_area.r
# Saves: charts/b_countries_now/03_top5_share_area.png (static, Amount) and charts/b_countries_now/03_top5_share_area.html (interactive)
#
# Step 1: static ggplot (my-dataviz house style) of the Amount view, saved as a PNG.
# Step 2: interactive echarts4r version. Controls at the top: a Scale switch (Amount / Share) and a two-handle
#         Period slider that sets the years shown; the band labels follow the last year in view.

library(tidyverse)
library(cowplot)
library(ltc)
source("charts/a_generations/echarts_helpers.r")   # loads echarts4r and htmlwidgets; save_echart()

if (!file.exists("data/emissions_country_year.csv")) {
  stop("Run this script from the project root: Rscript charts/b_countries_now/03_top5_share_area.r")
}

font    <- "sans"
caption <- "Data: PRIMAP-hist v2.2 (to 2018), OWID / Global Carbon Budget (2019-2024). CO2 only, excludes land use. Top four = largest emitters in the latest year."
hat     <- as.vector(ltc("hat"))
rest_label <- "Rest of the world"

# ---- Data ----
emissions <- read_csv("data/emissions_country_year.csv", show_col_types = FALSE)
groups    <- read_csv("data/country_groups.csv", show_col_types = FALSE)
countries <- emissions |> filter(iso_code %in% groups$iso_code[!groups$is_aggregate], !is.na(co2_mt))
last_year <- max(countries$year)
first_year <- min(countries$year)

top4 <- countries |> filter(year == last_year) |> slice_max(co2_mt, n = 4) |> pull(country)
# The UK gets its own band too: it was the largest emitter in the 1800s (55% of the world in 1850), and without it
# that lead would be hidden in "Rest of the world".
featured <- c(top4, "United Kingdom")
# Colors from ltc "hat", the same as the cumulative chart on the Explore page (China red, US blue, India yellow),
# plus mauve from ltc "franscoise" for the UK (hat's orange is too close to India's yellow, its crimson to China's red).
# No greens, since China is red. Rest of the world in grey. Stacked bottom to top in this order.
bandColors <- setNames(c(hat[c(3, 6, 1, 5)], as.vector(ltc("franscoise"))[2], "#a3a3a3"), c(featured, rest_label))
stopifnot(identical(top4, c("China", "United States", "India", "Russia")))   # colors above assume these four

bands <- countries |>
  mutate(band = if_else(country %in% featured, country, rest_label)) |>
  group_by(year, band) |>
  summarise(gt = sum(co2_mt) / 1000, .groups = "drop") |>
  complete(year, band = names(bandColors), fill = list(gt = 0)) |>
  group_by(year) |>
  mutate(share = gt / sum(gt) * 100) |>
  ungroup() |>
  mutate(band = factor(band, levels = names(bandColors)))
stopifnot(all(abs(tapply(bands$share, bands$year, sum) - 100) < 1e-6))   # every year adds up to 100%

title     <- "China emits a third of the world's CO2 today"
period    <- paste0(first_year, "–", last_year)
who       <- paste0(". Top four emitters of ", last_year, ", the UK (largest in the 1800s) and everyone else.")
subtitles <- c(
  amount = paste0("World annual CO2 emissions in billion tonnes (Gt), ", period, who),
  share  = paste0("Share of world annual CO2 emissions, ", period, who)
)

# ---- Step 1: static ggplot (Amount view) ----
# ggplot stacks the first factor level on top, so the levels are reversed to put China at the bottom.
static <- bands |> mutate(band = fct_rev(band))
ends <- static |>
  filter(year == last_year) |>
  arrange(band) |>
  mutate(mid = sum(gt) - (cumsum(gt) - gt / 2))   # middle of each band, counted from the top

p <- ggplot(static, aes(year, gt, fill = band)) +
  geom_area(color = "white", linewidth = 0.2) +
  geom_text(data = ends, aes(x = last_year + 2, y = mid, label = band, color = band),
            hjust = 0, fontface = "bold", size = 3.4, family = font) +
  scale_fill_manual(values = bandColors) +
  scale_color_manual(values = bandColors) +
  scale_x_continuous(breaks = seq(1850, 2000, 50), expand = expansion(mult = c(0, 0.2))) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  coord_cartesian(clip = "off") +
  labs(x = NULL, y = "World CO2 emissions (Gt per year)", title = title,
       subtitle = str_wrap(subtitles[["amount"]], 95), caption = str_wrap(caption, 120)) +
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
wide_of <- function(col, digits) {
  bands |> transmute(year, band, v = round(.data[[col]], digits)) |>
    pivot_wider(names_from = band, values_from = v) |> arrange(year)
}
wide_gt    <- wide_of("gt", 4)
wide_share <- wide_of("share", 2)
years <- wide_gt$year

# Years go on a category axis: echarts only stacks along y when x is a category (or time) axis. With two value
# axes it stacks the first numeric dimension, the years, and every band after the first slides off the chart.
# The chart is built with the Amount values; the Scale switch swaps in the Share values in the browser.
e <- wide_gt |> mutate(year = as.character(year)) |> e_charts(year)
for (b in names(bandColors)) {
  e <- e_area_(e, b, stack = "total", symbol = "none", smooth = FALSE,
               lineStyle = list(width = 0.8, color = "#ffffff"),   # thin white line between bands
               emphasis = list(disabled = TRUE))
}
# e_area_() sets its own empty areaStyle, so passing areaStyle above would be saved under a duplicate name; set it here.
e$x$opts$series <- map(e$x$opts$series, \(s) modifyList(s, list(areaStyle = list(opacity = 0.92))))
e <- e |>
  e_color(unname(bandColors)) |>
  e_x_axis(type = "category", boundaryGap = FALSE, splitLine = list(show = FALSE), axisLabel = list(color = "#555")) |>
  e_y_axis(min = 0, axisLabel = list(color = "#555"), nameLocation = "middle", nameGap = 48,
           nameTextStyle = list(color = "#555"), splitLine = list(lineStyle = list(color = "#e5e7eb"))) |>
  e_tooltip(trigger = "axis") |>   # formatter set in the browser, per scale
  e_legend(show = FALSE) |>
  e_toolbox(show = FALSE) |>
  e_title(title, subtitles[["amount"]], left = 0, top = 0, itemGap = 6,
          textStyle = list(fontSize = 20, fontWeight = 700, color = "#1f2a37"),
          subtextStyle = list(fontSize = 13.5, color = "#5b6472")) |>
  e_grid(top = 130, right = 150, bottom = 70, left = 70)
e$x$opts$graphic <- list(list(id = "caption", type = "text", left = 0, bottom = 6,
                              style = list(text = caption, fill = "#888", fontSize = 11)))

e <- e |>
  onRender("
    function(el, x, d) {
      var chart = echarts.getInstanceByDom(el);

      // ---- Controls under the subtitle: Scale switch and Period slider (two handles) ----
      var css = document.createElement('style');
      css.textContent = `
        .ctl-row { position: absolute; top: 70px; left: 0; z-index: 5; display: flex; flex-wrap: wrap; align-items: center;
                   gap: 12px 28px; font-family: Inter, system-ui, sans-serif; }
        .ctl-group { display: flex; align-items: center; gap: 12px; }
        .ctl-label { font-size: 11px; font-weight: 600; letter-spacing: .1em; color: #6b7280; }
        .seg { display: inline-flex; border: 1.5px solid #117B73; border-radius: 999px; overflow: hidden; }
        .seg button { font: 600 13px Inter, system-ui, sans-serif; height: 30px; padding: 0 14px; border: 0;
                      background: #fff; color: #173E38; cursor: pointer; transition: background .15s; }
        .seg button + button { border-left: 1.5px solid #117B73; }
        .seg button:hover { background: #E4EEE8; }
        .seg button[aria-pressed=true] { background: #117B73; color: #fff; }
        .seg button:focus-visible { outline: 3px solid #A9C9B8; outline-offset: -3px; }
        .period-track { position: relative; width: 240px; height: 24px; }
        .period-track::before { content: ''; position: absolute; left: 0; right: 0; top: 10px; height: 5px;
                                border-radius: 3px; background: #e5e7eb; }
        .period-fill { position: absolute; top: 10px; height: 5px; border-radius: 3px; background: #117B73; }
        .period-track input[type=range] { position: absolute; left: 0; top: 0; width: 100%; height: 24px; margin: 0;
                                    -webkit-appearance: none; appearance: none; background: none; pointer-events: none; }
        .period-track input[type=range]::-webkit-slider-thumb { -webkit-appearance: none; pointer-events: auto; cursor: pointer;
                                    width: 18px; height: 18px; border-radius: 50%; background: #117B73;
                                    border: 3px solid #fff; box-shadow: 0 1px 4px rgba(0, 0, 0, 0.35); }
        .period-track input[type=range]::-moz-range-thumb { pointer-events: auto; cursor: pointer; width: 14px; height: 14px;
                                    border-radius: 50%; background: #117B73; border: 3px solid #fff;
                                    box-shadow: 0 1px 4px rgba(0, 0, 0, 0.35); }
        .period-track input[type=range]:focus-visible { outline: none; }
        .period-track input[type=range]:focus-visible::-webkit-slider-thumb { outline: 3px solid #A9C9B8; }
        .period-years { font-size: 17px; font-weight: 700; color: #1f2a37; min-width: 92px; }
      `;
      document.head.appendChild(css);
      el.style.position = 'relative';

      function make(tag, cls, text) {
        var n = document.createElement(tag);
        if (cls) n.className = cls;
        if (text) n.textContent = text;
        return n;
      }
      var row = make('div', 'ctl-row');

      var scaleGroup = make('div', 'ctl-group'), seg = make('div', 'seg'), buttons = {};
      seg.setAttribute('role', 'group'); seg.setAttribute('aria-label', 'Scale');
      [['amount', 'Amount (Gt)'], ['share', 'Share (%)']].forEach(function(o) {
        var b = make('button', '', o[1]);
        b.addEventListener('click', function() { setMode(o[0]); });
        buttons[o[0]] = b; seg.appendChild(b);
      });
      scaleGroup.appendChild(make('span', 'ctl-label', 'SCALE')); scaleGroup.appendChild(seg);

      var periodGroup = make('div', 'ctl-group'), track = make('div', 'period-track'), fill = make('div', 'period-fill');
      var lo = make('input'), hi = make('input');
      [lo, hi].forEach(function(r) { r.type = 'range'; r.min = 0; r.max = d.years.length - 1; r.step = 1; });
      lo.value = 0; hi.value = d.years.length - 1;
      lo.setAttribute('aria-label', 'First year'); hi.setAttribute('aria-label', 'Last year');
      var out = make('span', 'period-years');
      track.appendChild(fill); track.appendChild(lo); track.appendChild(hi);
      [make('span', 'ctl-label', 'PERIOD'), track, out].forEach(function(n) { periodGroup.appendChild(n); });

      row.appendChild(scaleGroup); row.appendChild(periodGroup);
      el.appendChild(row);

      var mode = 'amount';
      function fmtGt(v) { return v >= 1 ? v.toFixed(1) : v.toPrecision(2); }

      // Amount: the y axis tops out just above the largest world total in the years shown, so early periods are readable.
      function niceMax(m) {
        var p = Math.pow(10, Math.floor(Math.log10(m))), r = m / p;
        var steps = [1, 1.5, 2, 3, 4, 5, 6, 8, 10];
        for (var s = 0; s < steps.length; s++) if (r <= steps[s]) return steps[s] * p;
        return 10 * p;
      }

      // ---- Band labels at the right, in each band's color, at the middle of the band in the last year shown ----
      function placeLabels() {
        var i = +hi.value, base = 0, items = [], vals = d.values[mode];   // i: index of the last year shown
        var xr = chart.convertToPixel({gridIndex: 0}, [i, 0])[0] + 10;
        d.bands.forEach(function(b, k) {
          var v = vals[k][i];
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

      // One function applies the scale and the period every time, so changing one never resets the other.
      function update() {
        if (+lo.value > +hi.value - 1) {   // keep at least two years between the handles
          if (this === lo) lo.value = +hi.value - 1; else hi.value = +lo.value + 1;
        }
        var a = +lo.value, b = +hi.value, n = d.years.length - 1, share = mode === 'share';
        fill.style.left = (a / n * 100) + '%'; fill.style.width = ((b - a) / n * 100) + '%';
        out.textContent = d.years[a] + '\\u2013' + d.years[b];
        var top = 100;
        if (!share) { top = 0; for (var i = a; i <= b; i++) top = Math.max(top, d.total[i]); top = niceMax(top); }
        chart.setOption({
          title: [{subtext: d.subtitles[mode]}],
          series: d.values[mode].map(function(v) { return {data: v}; }),
          xAxis: [{min: a, max: b}],   // category axis: min and max are year indexes
          yAxis: [{max: top, interval: share ? 20 : null, name: share ? 'Share of world CO2 emissions' : 'World CO2 emissions (Gt per year)',
                   axisLabel: {formatter: share ? '{value}%' : '{value}'}}],
          tooltip: {formatter: function(ps) {
            var yi = ps[0].dataIndex, s = '<b>' + ps[0].axisValue + '</b>';
            ps.slice().reverse().forEach(function(p) {   // top band first, as on the chart
              s += '<br>' + p.marker + p.seriesName + ': ' + (share ? p.value.toFixed(1) + '%' : fmtGt(p.value) + ' Gt');
            });
            return s + '<br><b>World: ' + fmtGt(d.total[yi]) + ' Gt</b>';   // the total, in both scales
          }}
        });
      }
      function setMode(m) {
        mode = m;
        Object.keys(buttons).forEach(function(k) { buttons[k].setAttribute('aria-pressed', k === m); });
        update();
      }
      lo.addEventListener('input', update);
      hi.addEventListener('input', update);
      // Place the labels after each render in which the chart size, scale or years changed (the widget can change size
      // after it first draws). Placing them renders again, with the same key, so this stops there.
      var lastKey = '';
      chart.on('finished', function() {
        var key = chart.getWidth() + 'x' + chart.getHeight() + ':' + mode + ':' + lo.value + '-' + hi.value;
        if (key !== lastKey) { lastKey = key; placeLabels(); }
      });
      setMode('amount');
    }
  ", data = list(
    years     = years,
    bands     = names(bandColors),
    colors    = unname(bandColors),
    subtitles = as.list(subtitles),
    total     = round(rowSums(select(wide_gt, -year)), 4),
    values    = list(amount = map(names(bandColors), \(b) wide_gt[[b]]),
                     share  = map(names(bandColors), \(b) wide_share[[b]]))
  ))

save_echart(e, "charts/b_countries_now/03_top5_share_area.html")
