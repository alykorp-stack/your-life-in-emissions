# Who led global emissions in each year of a person's life, and by how much (scrollytelling step 4).
#
# Dumbbell chart of the gap between the largest and second largest emitter. Each year is one frame: two dots on a fixed
# horizontal axis (annual emissions in Gt; 0-15 Gt for CO2, a fixed range for CH4), one for the largest and one for the second
# largest emitter that year, labeled with their names and values, joined by a bar that is the gap. Each country keeps the same
# color whatever its rank. A large year label and a line such as "USA leads China by 2.4 Gt" sit above the dumbbell.
# Press Play to step through the years from the birth year to 2024 and watch the gap grow or shrink; the slider picks a year.
# History is assigned to today's borders (e.g. the USSR is split among its successor states, so Russia ranks high before 1991).
# Data: data/emissions_country_year.csv (co2_mt, ch4_mtco2e, co2_rank_annual, ch4_rank_annual, co2_share_annual, ch4_share_annual)
# Run from the project root:  Rscript charts/d_scrollytelling/04_leaders_lifetime.r [birth_year]   (default 1988)
# Saves: charts/d_scrollytelling/04_leaders_lifetime.png (static, CO2) and charts/d_scrollytelling/04_leaders_lifetime.html (interactive)
#
# Step 1: static ggplot (my-dataviz house style): the same dumbbells, one row per year of the lifetime, saved as a PNG.
# Step 2: interactive echarts4r version: one year at a time, with Play, a year slider, the gas and (outside the story page) the birth year.

library(tidyverse)
library(cowplot)
library(ltc)
source("charts/a_generations/echarts_helpers.r")   # loads echarts4r and htmlwidgets; save_echart()

args  <- commandArgs(trailingOnly = TRUE)
BIRTH <- if (length(args)) as.integer(args[1]) else 1988L

font    <- "sans"
palette <- c("#117B73", "#CF7453", "#E8B86A", "#173E38", "#7FB59A", "#8F3F26", "#5CB8AE", "#A8761A", "#6B8A84", "#8A9A96")
caption <- "Data: PRIMAP-hist v2.2, Global Carbon Budget, EDGAR. Excludes land use. CH₄ at GWP100 = 27.9. History is assigned to today's borders."
short   <- c("United States" = "U.S.", "United Kingdom" = "UK")
the_names <- c("United States", "United Kingdom", "Netherlands", "Czech Republic", "United Arab Emirates", "Philippines")   # "the U.S."
CO2_MAX <- 15   # fixed CO2 axis (Gt per year), so position and bar length compare across years

master <- read_csv("data/emissions_country_year.csv", show_col_types = FALSE)
FIRST_YEAR <- min(master$year)
LAST_YEAR  <- max(master$year)
stopifnot(BIRTH >= FIRST_YEAR, BIRTH <= LAST_YEAR)

# The largest and second largest emitter of each year and gas, with their emissions in Gt
value_col <- c(co2 = "co2_mt", ch4 = "ch4_mtco2e")
top2 <- map(c(co2 = "co2", ch4 = "ch4"), \(g) {
  master |>
    transmute(year, country, rank = .data[[paste0(g, "_rank_annual")]], share = .data[[paste0(g, "_share_annual")]],
              gt = .data[[value_col[[g]]]] / 1000) |>
    filter(rank <= 3) |>
    arrange(year, rank, desc(share), country) |>       # a tie (CO2 in 1861: Germany and France) goes to the larger share
    slice_head(n = 3, by = year) |>
    mutate(rank = row_number(), .by = year) |>
    filter(rank <= 2)
})
stopifnot(all(map_lgl(top2, \(t) all(count(t, year)$n == 2))))
stopifnot(max(top2$co2$gt) <= CO2_MAX)   # the fixed CO2 axis holds every year

# Fixed CH4 axis: the largest value in the data, rounded up to the next 0.5 Gt
CH4_MAX <- ceiling(max(top2$ch4$gt) * 2) / 2

# One fixed color per country across both gases, in order of first appearance
countries <- bind_rows(top2) |> arrange(year) |> pull(country) |> unique()
stopifnot(length(countries) <= length(palette))
countryColors <- setNames(palette[seq_along(countries)], countries)

# ---- Title and subtitle text, built from the data ----
# Runs of consecutive years with the same leader since the birth year. The same rules are in the browser script below
# (title_text / subtitle_parts), so the static and interactive charts say the same thing.
lead_runs <- \(t, birth) t |> filter(year >= birth, rank == 1) |> arrange(year) |>
  mutate(run = consecutive_id(country)) |>
  summarise(from = min(year), to = max(year), .by = c(run, country)) |>
  mutate(n = to - from + 1)
the   <- \(c) paste0(if_else(c %in% the_names, "the ", ""), coalesce(short[c], c))   # "the U.S.", "China"
cap1  <- \(s) paste0(toupper(substr(s, 1, 1)), substring(s, 2))
span  <- \(from, to) if_else(from == to, as.character(from), paste0(from, "–", to))
# "China passed the U.S. as the top CO2 emitter in 2006"; with one leader: "China was the top CO2 emitter in every year since 1990"
title_text <- \(runs, gas, birth) {
  k <- nrow(runs)
  if (k == 1) return(paste0(cap1(the(runs$country)), " was the top ", gas, " emitter ",
                            if (runs$n == 1) paste0("in ", runs$from) else paste0("in every year since ", birth)))
  paste0(cap1(the(runs$country[k])), " passed ", the(runs$country[k - 1]), " as the top ", gas, " emitter in ", runs$from[k])
}
# "Since 1988, the U.S. led for 18 years (1988–2005) and China for 19 (2006–2024)"
subtitle_text <- \(runs, birth) {
  if (nrow(runs) == 1) return(paste0("Since ", birth, ", ", the(runs$country), " led in ",
                                     if (runs$n == 1) "that year" else paste0("all ", runs$n, " years"), " (", span(runs$from, runs$to), ")"))
  parts <- paste0(the(runs$country), if_else(seq_len(nrow(runs)) == 1, " led", ""), " for ", runs$n,
                  if_else(seq_len(nrow(runs)) == 1 | runs$n == 1, if_else(runs$n == 1, " year", " years"), ""),
                  " (", span(runs$from, runs$to), ")")
  paste0("Since ", birth, ", ", paste(head(parts, -1), collapse = ", "), " and ", tail(parts, 1))
}

# ---- Step 1: static ggplot (CO2): one dumbbell per year of the lifetime ----
life <- top2$co2 |> filter(year >= BIRTH)
bars <- life |> summarise(lo = min(gt), hi = max(gt), .by = year)
runs_co2 <- lead_runs(top2$co2, BIRTH)
headline <- title_text(runs_co2, "CO₂", BIRTH)

p <- ggplot(life, aes(gt, year)) +
  geom_segment(data = bars, aes(x = lo, xend = hi, y = year, yend = year), inherit.aes = FALSE, color = "grey80", linewidth = 1.6) +
  geom_point(aes(color = country), size = 2.6) +
  scale_color_manual(values = countryColors, labels = \(x) coalesce(short[x], x), name = NULL) +
  scale_x_continuous(limits = c(0, CO2_MAX), expand = expansion(mult = c(0, 0.02))) +
  scale_y_reverse(breaks = scales::breaks_pretty()) +
  labs(x = "Annual CO₂ emissions (Gt per year)", y = NULL, title = headline,
       subtitle = paste0(subtitle_text(runs_co2, BIRTH), ".\nEach row is one year: the two largest emitters and the gap between them."),
       caption = caption) +
  theme_minimal_vgrid(font_family = font) +
  theme(legend.position = "top", legend.justification = "left",   # a legend here: the same colors repeat on every row
        plot.title = element_text(size = 13), plot.subtitle = element_text(size = 10.5, color = "grey30"),
        plot.title.position = "plot", plot.caption.position = "plot", plot.caption = element_text(size = 8),
        panel.background = element_rect(fill = "white", color = NA),
        plot.background = element_rect(fill = "white", color = NA))

ggsave("charts/d_scrollytelling/04_leaders_lifetime.png", p, width = 9, height = 6, dpi = 300)

# ---- Step 2: interactive echarts4r ----
# Per gas and year: who was 1st and 2nd, and their Gt. The browser draws one year at a time.
lead_js <- map(top2, \(t) {
  t <- arrange(t, year, rank)
  list(first = t$country[t$rank == 1], second = t$country[t$rank == 2],
       v1 = round(t$gt[t$rank == 1], 3), v2 = round(t$gt[t$rank == 2], 3))
})

e <- tibble(x = 0, y = 0) |> e_charts(x) |> e_line(y)   # placeholder, the real chart is built by the script below

e <- e |> htmlwidgets::onRender("
  function(el, x, d) {
    var chart = echarts.getInstanceByDom(el);
    var q = new URLSearchParams(location.search); if (q.get('birth')) d.birth = +q.get('birth');
    var embed = q.get('embed') === '1';
    el.style.position = 'relative';
    var css = document.createElement('style');
    css.textContent = `
      .c4 { font-family: Inter, system-ui, sans-serif; position: absolute; top: 8px; left: 0; right: 0; z-index: 5; color: #173E38; }
      .c4 .row { display: flex; flex-wrap: wrap; gap: 12px; align-items: flex-end; }
      .c4 label { display: block; font-size: 12px; font-weight: 600; margin: 0 0 3px 2px; }
      .c4 input[type=number], .c4 select { font: 600 14px Inter, system-ui, sans-serif; height: 34px; padding: 0 10px; color: #173E38;
                              background: #F7F8F3; border: 2px solid #117B73; border-radius: 10px; }
      .c4 input[type=number] { width: 88px; }
      .c4 button { font: 700 14px Inter, system-ui, sans-serif; height: 34px; min-width: 92px; padding: 0 14px; color: #fff;
                   background: #117B73; border: 0; border-radius: 10px; cursor: pointer; }
      .c4 button:hover { background: #173E38; }
      .c4 .yr-wrap { flex: 1; min-width: 160px; display: flex; align-items: center; gap: 8px; height: 34px; }
      .c4 .yr-wrap span { font-size: 12px; font-weight: 600; color: #4F6F68; }
      .c4 input[type=range] { flex: 1; accent-color: #117B73; cursor: pointer; }
      .c4 .rng-box { position: relative; flex: 1; display: flex; align-items: center; height: 34px; }
      .c4 .rng-box input { width: 100%; margin: 0; }
      .c4 .tp-tick { position: absolute; top: 25px; width: 2px; height: 7px; margin-left: -1px; border-radius: 1px; }
      .c4 .tp { position: absolute; top: 33px; font-size: 11px; font-weight: 700; white-space: nowrap; }
      .c4-head { position: absolute; top: 84px; left: 0; right: 0; z-index: 4; font-family: Inter, system-ui, sans-serif; pointer-events: none; }
      .c4-head .t { font-size: 17px; font-weight: 700; color: #1f2a37; margin-bottom: 4px; }
      .c4-head .s { font-size: 13px; line-height: 1.45; color: #4F6F68; }
      .c4-head .sq { margin-right: 4px; }
      .c4 button:focus-visible, .c4 input:focus-visible, .c4 select:focus-visible { outline: 3px solid #A9C9B8; outline-offset: 2px; }
    `;
    document.head.appendChild(css);
    chart.clear();   // drop the placeholder series; render() builds the chart and then only updates it, so frames animate
    var state = {birth: d.birth, gas: 'co2', year: d.birth};
    function mk(tag, attrs, text) {
      var n = document.createElement(tag);
      Object.keys(attrs || {}).forEach(function(k) { n.setAttribute(k, attrs[k]); });
      if (text) n.textContent = text; return n;
    }
    function field(label, ctl) { var w = mk('div'); w.appendChild(mk('label', {}, label)); w.appendChild(ctl); return w; }
    var box = mk('div', {class: 'c4'}), row = mk('div', {class: 'row'});
    var inBirth = mk('input', {type: 'number', min: d.first, max: d.last, value: state.birth});
    var selGas = mk('select');
    [['co2', 'CO₂'], ['ch4', 'CH₄ (as CO₂e)']].forEach(function(g) { selGas.appendChild(mk('option', {value: g[0]}, g[1])); });
    var play = mk('button', {type: 'button', 'aria-label': 'Play through the years'}, '\\u25B6 Play');
    var rng = mk('input', {type: 'range', step: 1, 'aria-label': 'Year'});
    var lo = mk('span'), hi = mk('span', {}, String(d.last)), wrap = mk('div', {class: 'yr-wrap'});
    var rngBox = mk('div', {class: 'rng-box'}), marks = mk('div');   // marks: the turning points, under the slider
    rngBox.appendChild(rng); rngBox.appendChild(marks);
    [lo, rngBox, hi].forEach(function(n) { wrap.appendChild(n); });
    var birthField = field('Birth year', inBirth);
    if (embed) birthField.style.display = 'none';
    var yearField = field('Year', wrap);
    yearField.style.flex = '1';   // the slider takes the rest of the row, so the turning-point labels have room
    [birthField, field('Gas', selGas), field('\\u00A0', play), yearField].forEach(function(n) { row.appendChild(n); });
    box.appendChild(row); el.appendChild(box);
    var head = mk('div', {class: 'c4-head'}), headTitle = mk('div', {class: 't'}), headSub = mk('div', {class: 's'});
    head.appendChild(headTitle); head.appendChild(headSub); el.appendChild(head);

    function shortName(n) { return d.short[n] || n; }
    function fmt(v) { return v >= 1 ? v.toFixed(1) : v.toFixed(2); }
    var fontFamily = 'Inter, system-ui, sans-serif';

    // ---- Text built from the data (same rules as title_text / subtitle_text in R) ----
    function the(c) { return (d.the.indexOf(c) >= 0 ? 'the ' : '') + shortName(c); }   // 'the U.S.', 'China'
    function cap(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
    function span(r) { return r.from === r.to ? String(r.from) : r.from + '\\u2013' + r.to; }
    // Runs of consecutive years with the same leader, from the birth year to the last year
    function runsFor(g, birth) {
      var L = d.lead[g], out = [];
      for (var y = birth; y <= d.last; y++) {
        var c = L.first[y - d.first], r = out[out.length - 1];
        if (r && r.c === c) { r.to = y; r.n++; } else out.push({c: c, from: y, to: y, n: 1});
      }
      return out;
    }
    // 'China passed the U.S. as the top CO2 emitter in 2006'; one leader: 'China was the top CO2 emitter in every year since 1990'
    function titleText(runs, gasName, birth) {
      var k = runs.length, r = runs[k - 1];
      if (k === 1) return cap(the(r.c)) + ' was the top ' + gasName + ' emitter ' + (r.n === 1 ? 'in ' + r.from : 'in every year since ' + birth);
      return cap(the(r.c)) + ' passed ' + the(runs[k - 2].c) + ' as the top ' + gasName + ' emitter in ' + r.from;
    }
    // 'Since 1988, ■ the U.S. led for 18 years (1988–2005) and ■ China for 19 (2006–2024)', each square in the leader's color
    // Returns HTML: the title and subtitle are page text above the chart (not canvas text), so the colored squares and the
    // words are laid out by the browser and never overlap.
    function subtitle(runs, birth) {
      var sq = function(r) { return '<span class=\"sq\" style=\"color:' + d.colors[r.c] + '\">\\u25A0</span>'; };
      if (runs.length === 1) {
        var r = runs[0];
        return 'Since ' + birth + ', ' + sq(r) + the(r.c) + ' led in ' + (r.n === 1 ? 'that year' : 'all ' + r.n + ' years') + ' (' + span(r) + ')';
      }
      var parts = runs.map(function(r, k) {
        return sq(r) + the(r.c) + (k === 0 ? ' led' : '') + ' for ' + r.n + (k === 0 || r.n === 1 ? (r.n === 1 ? ' year' : ' years') : '') + ' (' + span(r) + ')';
      });
      return 'Since ' + birth + ', ' + parts.slice(0, -1).join(', ') + ' and ' + parts[parts.length - 1];
    }
    // Turning points under the slider: a tick and '2006: China leads' at each change of leader (only the year when there are many)
    function drawMarks(runs) {
      marks.innerHTML = '';
      var years = d.last - state.birth, many = runs.length > 3;
      if (years <= 0) return;
      runs.slice(1).forEach(function(r) {
        var p = (r.from - state.birth) / years * 100, left = 'calc(' + p + '% + ' + ((0.5 - p / 100) * 16) + 'px)';   // follows the thumb
        var tick = mk('div', {class: 'tp-tick'}), lab = mk('div', {class: 'tp'}, many ? String(r.from) : r.from + ': ' + shortName(r.c) + ' leads');
        tick.style.left = lab.style.left = left;
        tick.style.background = lab.style.color = d.colors[r.c];
        lab.style.transform = p > 80 ? 'translateX(-100%)' : p < 20 ? 'none' : 'translateX(-50%)';
        marks.appendChild(tick); marks.appendChild(lab);
      });
    }
    var marksKey = '';

    // Draws one year. The fixed x axis (0-15 Gt for CO2) makes dot positions and the bar length comparable across years.
    function render(animate) {
      var g = state.gas, L = d.lead[g], i = state.year - d.first, gasName = g === 'co2' ? 'CO₂' : 'CH₄';
      var c1 = L.first[i], c2 = L.second[i], v1 = L.v1[i], v2 = L.v2[i], max = d.xmax[g];
      var runs = runsFor(g, state.birth);
      headTitle.textContent = titleText(runs, gasName, state.birth);
      headSub.innerHTML = subtitle(runs, state.birth);
      if (marksKey !== g + state.birth) { marksKey = g + state.birth; drawMarks(runs); }
      // In the year the lead changes hands the line says so
      var prev = state.year > state.birth ? L.first[i - 1] : null;
      var gapText = prev && prev !== c1 ? cap(the(c1)) + ' passes ' + the(prev) + ' and leads by ' + fmt(v1 - v2) + ' Gt'
                                        : cap(the(c1)) + ' leads ' + the(c2) + ' by ' + fmt(v1 - v2) + ' Gt';
      var dot = function(name, v, above) {
        return {name: name, value: [v, 0], itemStyle: {color: d.colors[name]},
                label: {show: true, position: above ? 'top' : 'bottom', distance: 12, color: d.colors[name], fontFamily: fontFamily,
                        formatter: '{n|' + shortName(name) + '}\\n{v|' + fmt(v) + ' Gt}',
                        rich: {n: {fontSize: 15, fontWeight: 700, color: d.colors[name], lineHeight: 20},
                               v: {fontSize: 13, color: '#304B47', lineHeight: 18}}}};
      };
      chart.setOption({
        animationDurationUpdate: animate ? 350 : 0, animationEasingUpdate: 'linear',
        grid: {top: '47%', height: 170, left: 40, right: 50},   // tall enough that the label under the dot clears the axis
        xAxis: {type: 'value', min: 0, max: max, splitLine: {lineStyle: {color: '#e5e7eb'}},
                name: 'Annual ' + gasName + (g === 'co2' ? '' : ' (as CO₂e)') + ' emissions (Gt per year)', nameLocation: 'middle', nameGap: 30,
                nameTextStyle: {color: '#4F6F68', fontFamily: fontFamily}, axisLabel: {color: '#4F6F68', fontFamily: fontFamily}},
        yAxis: {type: 'value', min: -1, max: 1, show: false},
        tooltip: {show: false},
        legend: {show: false},
        graphic: [
          {id: 'year', type: 'text', left: 0, top: '25%', style: {text: String(state.year), fontSize: 64, fontWeight: 800, fill: '#173E38', fontFamily: fontFamily}},
          {id: 'gap', type: 'text', left: 4, top: '37%', style: {
             text: gapText, fontSize: 20, fontWeight: 600, fill: '#304B47', fontFamily: fontFamily}},
          {id: 'caption', type: 'text', left: 0, bottom: 6, style: {text: d.caption, fill: '#5D7571', fontSize: 11, fontFamily: fontFamily}}
        ],
        series: [
          {id: 'bar', type: 'line', data: [[v2, 0], [v1, 0]], symbol: 'none', silent: true, z: 1,
           lineStyle: {width: 10, color: '#D3DED6', cap: 'round'}},
          {id: 'dots', type: 'scatter', symbolSize: 24, z: 2, silent: true,
           data: [dot(c1, v1, true), dot(c2, v2, false)]}
        ]
      });
      rng.value = state.year;
      lo.textContent = String(state.birth);
    }

    // Play steps through the years; it starts over at the birth year if already at the end.
    var timer = null;
    function stop() { clearInterval(timer); timer = null; play.textContent = '\\u25B6 Play'; }
    play.addEventListener('click', function() {
      if (timer) { stop(); return; }
      if (state.year >= d.last) state.year = state.birth;
      render(false);
      play.textContent = '\\u275A\\u275A Pause';
      timer = setInterval(function() {
        if (state.year >= d.last) { stop(); return; }
        state.year++; render(true);
      }, 450);
    });
    function setBirth(v) {
      state.birth = v; state.year = Math.max(state.year, v);
      rng.min = v; rng.max = d.last; render(false);
    }
    rng.addEventListener('input', function() { stop(); state.year = +rng.value; render(false); });
    inBirth.addEventListener('change', function() {
      var v = Math.round(+inBirth.value); if (!(v >= d.first && v <= d.last)) { inBirth.value = state.birth; return; }
      stop(); setBirth(v);
    });
    selGas.addEventListener('change', function() { state.gas = selGas.value; render(false); });
    window.addEventListener('resize', function() { render(false); });
    setBirth(state.birth);
  }
", data = list(lead = lead_js, colors = as.list(countryColors), short = as.list(short), the = the_names,
               xmax = list(co2 = CO2_MAX, ch4 = CH4_MAX), caption = caption, birth = BIRTH, first = FIRST_YEAR, last = LAST_YEAR))

dir.create("charts/d_scrollytelling", showWarnings = FALSE, recursive = TRUE)
save_echart(e, "charts/d_scrollytelling/04_leaders_lifetime.html")
