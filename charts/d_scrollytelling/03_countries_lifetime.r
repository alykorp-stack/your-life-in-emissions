# Which countries emitted the most during a person's lifetime (scrollytelling step 3).
#
# Lines are each country's running total of emissions since the birth year, in Gt (CO2, or CH4 as CO2e). The default is the five
# countries with the largest total since birth; the interactive version lets the visitor tick any country in a sidebar to show or hide it, find one by name, remove
# one, switch gas, switch between four measures (total emissions, emissions per person, cumulative emissions since 1850 and emissions per
# unit of GDP), switch to emissions per year, and change the birth year. Per person = tonnes per resident (the master table's per capita columns). The per person default ranking only includes
# countries with at least 1 million people (MIN_POP), because very small states top any per person list; any country can still be added.
# Countries only (aggregates such as regions and income groups are dropped); the world total is the sum of the countries.
# Data: data/emissions_country_year.csv, data/country_groups.csv
# Run from the project root:  Rscript charts/d_scrollytelling/03_countries_lifetime.r [birth_year]   (default 1988)
# Saves: charts/d_scrollytelling/03_countries_lifetime.png and 03_countries_lifetime_per_person.png (static) and charts/d_scrollytelling/03_countries_lifetime.html (interactive)
#
# Step 1: static ggplot (my-dataviz house style), saved as two PNGs: top 5 countries for CO2, total and per person.
# Step 2: interactive echarts4r version of the same chart, saved as standalone HTML. The controls above the chart change the
#         birth year, gas and view; the sidebar lists every country (ranked by the chosen measure) and a click shows or hides its line. Prototype of the countries
#         step on the scrollytelling page.

library(tidyverse)
library(cowplot)
library(ltc)
library(ggrepel)
source("charts/a_generations/echarts_helpers.r")   # loads echarts4r and htmlwidgets; save_echart()

args  <- commandArgs(trailingOnly = TRUE)
BIRTH <- if (length(args)) as.integer(args[1]) else 1988L
TOP_N <- 5
MIN_POP <- 1e6   # per person ranking: minimum population in the last year

font    <- "sans"
hat     <- as.vector(ltc("hat"))
palette <- c("#117B73", "#CF7453", "#E8B86A", "#173E38", "#7FB59A", "#8F3F26", "#5CB8AE", "#A8761A", "#6B8A84", "#8A9A96")   # blue, red, green, yellow, ... one color per line
caption <- "Data: PRIMAP-hist v2.2, Global Carbon Budget, EDGAR. Excludes land use. CH4 at GWP100 = 27.9. Countries missing a value count as zero."

groups <- read_csv("data/country_groups.csv", show_col_types = FALSE)
d <- read_csv("data/emissions_country_year.csv", show_col_types = FALSE) |>
  filter(iso_code %in% groups$iso_code[!groups$is_aggregate]) |>
  # GDP: World Bank, constant 2015 US$ (NY.GDP.MKTP.KD), 1960 onwards, joined on iso_code and year. It is inflation-adjusted, unlike the
  # master table's current-US$ GDP, so intensities from different decades are comparable. Missing GDP stays NA (never 0).
  left_join(
    read_csv("data/raw/gdp/API_NY.GDP.MKTP.KD_DS2_en_csv_v2_64492.csv", skip = 4, show_col_types = FALSE) |>
      select(iso_code = `Country Code`, matches("^[0-9]{4}$")) |>
      pivot_longer(-iso_code, names_to = "year", values_to = "gdp_kd") |>
      mutate(year = as.numeric(year)),
    by = c("iso_code", "year")) |>
  mutate(gdp_kd = if_else(!is.na(gdp_kd) & gdp_kd > 0, gdp_kd, NA_real_)) |>
  transmute(country, year, CO2 = co2_mt, CH4 = ch4_mtco2e, CO2pc = co2_per_capita, CH4pc = ch4_per_capita, pop = population,
            CO2cum = co2_cum, CH4cum = ch4_cum,                         # Mt, cumulative since 1850
            CO2gdp = co2_mt * 1e9 / gdp_kd, CH4gdp = ch4_mtco2e * 1e9 / gdp_kd,   # kg per constant-2015 US$ (Mt * 1e9 kg / $)
            has_gdp = !is.na(gdp_kd))
FIRST_YEAR <- min(d$year)
LAST_YEAR  <- max(d$year)
stopifnot(BIRTH >= FIRST_YEAR, BIRTH <= LAST_YEAR, !anyDuplicated(distinct(d, country, year)[c("country", "year")]))
eligible <- d |> filter(year == LAST_YEAR, pop >= MIN_POP) |> pull(country)

# ---- Step 1: static ggplot (CO2, top 5 since birth) ----
since <- d |> filter(year >= BIRTH) |>
  mutate(CO2 = coalesce(CO2, 0)) |>
  arrange(country, year) |>
  mutate(gt = CO2 / 1000)
totals <- since |> summarise(total = sum(CO2) / 1000, .by = country) |> arrange(desc(total))
top <- totals |> slice_head(n = TOP_N)
world_total <- sum(totals$total)
share_top <- sum(top$total) / world_total

topColors <- setNames(palette[seq_len(TOP_N)], top$country)
lines <- since |> filter(country %in% top$country) |> mutate(country = factor(country, levels = top$country))
ends <- lines |> filter(year == LAST_YEAR)

headline <- paste0("Born in ", BIRTH, ": ", paste(top$country[1:2], collapse = " and "), " lead CO2 emissions during your lifetime")
subtitle <- paste0("The top ", TOP_N, " countries emitted ", round(100 * share_top), "% of all CO2 since ", BIRTH,
                   " (", round(world_total), " Gt); ", top$country[1], " alone ", round(100 * top$total[1] / world_total), "%")

p <- ggplot(lines, aes(year, gt, color = country)) +
  geom_line(linewidth = 1) +
  geom_text_repel(data = ends, aes(label = country), hjust = 0, direction = "y", nudge_x = 0.8, size = 3.8, family = font,
                  segment.color = NA, show.legend = FALSE) +
  scale_color_manual(values = topColors) +
  scale_x_continuous(expand = expansion(mult = c(0.02, 0.2)),
                     breaks = \(lims) { b <- round(scales::breaks_pretty()(lims)); unique(b[b <= LAST_YEAR]) }) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), labels = scales::comma) +
  labs(x = NULL, y = "CO2 emitted per year (Gt)", title = headline, subtitle = subtitle, caption = caption) +
  theme_minimal_hgrid(font_family = font) +
  theme(legend.position = "none", plot.title = element_text(size = 13), plot.subtitle = element_text(size = 10.5, color = "grey30"),
        plot.title.position = "plot", plot.caption.position = "plot", plot.caption = element_text(size = 8),
        panel.background = element_rect(fill = "white", color = NA),
        plot.background = element_rect(fill = "white", color = NA))

ggsave("charts/d_scrollytelling/03_countries_lifetime.png", p, width = 9, height = 5.5, dpi = 300)

# Per person version: tonnes of CO2 per resident each year, countries with at least MIN_POP people ranked by their average since birth
pc <- d |> filter(year >= BIRTH, country %in% eligible) |> mutate(CO2pc = coalesce(CO2pc, 0))
top_pc <- pc |> summarise(avg = mean(CO2pc), .by = country) |> arrange(desc(avg)) |> slice_head(n = TOP_N)
pcColors <- setNames(palette[seq_len(TOP_N)], top_pc$country)
lines_pc <- pc |> filter(country %in% top_pc$country) |> mutate(country = factor(country, levels = top_pc$country))
p_pc <- ggplot(lines_pc, aes(year, CO2pc, color = country)) +
  geom_line(linewidth = 1) +
  geom_text_repel(data = filter(lines_pc, year == LAST_YEAR), aes(label = country), hjust = 0, direction = "y", nudge_x = 0.8,
                  size = 3.8, family = font, segment.color = NA, show.legend = FALSE) +
  scale_color_manual(values = pcColors) +
  scale_x_continuous(expand = expansion(mult = c(0.02, 0.2)),
                     breaks = \(lims) { b <- round(scales::breaks_pretty()(lims)); unique(b[b <= LAST_YEAR]) }) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "CO2 per person (tonnes per year)",
       title = paste0("Born in ", BIRTH, ": per person, ", top_pc$country[1], " leads CO2 emissions during your lifetime"),
       subtitle = paste0("Ranked by average tonnes per person per year since ", BIRTH, " among countries with at least ", MIN_POP / 1e6,
                         " million people.\nBy total emissions the top three are ", paste(top$country[1:2], collapse = ", "), " and ", top$country[3], "."),
       caption = paste0(sub("Excludes land use. CH4 at GWP100 = 27.9. Countries missing a value count as zero.", "Excludes land use.", caption, fixed = TRUE),
                        if ("Kuwait" %in% top_pc$country && BIRTH <= 1991) " Kuwait's 1991 spike is the Gulf War oil-well fires." else "")) +
  theme_minimal_hgrid(font_family = font) +
  theme(legend.position = "none", plot.title = element_text(size = 13), plot.subtitle = element_text(size = 10, color = "grey30"),
        plot.title.position = "plot", plot.caption.position = "plot", plot.caption = element_text(size = 8),
        panel.background = element_rect(fill = "white", color = NA),
        plot.background = element_rect(fill = "white", color = NA))
ggsave("charts/d_scrollytelling/03_countries_lifetime_per_person.png", p_pc, width = 9, height = 5.5, dpi = 300)

# ---- Step 2: interactive echarts4r ----
# All countries' yearly values go into the page (one array per gas, years in order); the browser does the sums, so any birth
# year, gas and country set works without re-running R.
years <- FIRST_YEAR:LAST_YEAR
country_js <- d |>
  complete(country, year = years) |>
  arrange(country, year) |>
  summarise(CO2 = list(round(CO2, 1)), CH4 = list(round(CH4, 1)), CO2pc = list(round(CO2pc, 2)), CH4pc = list(round(CH4pc, 2)),
            CO2cum = list(round(CO2cum, 1)), CH4cum = list(round(CH4cum, 1)),
            CO2gdp = list(round(CO2gdp, 4)), CH4gdp = list(round(CH4gdp, 4)),
            pop = last(pop), .by = country) |>
  pmap(\(country, CO2, CH4, CO2pc, CH4pc, CO2cum, CH4cum, CO2gdp, CH4gdp, pop)
         list(name = country, CO2 = CO2, CH4 = CH4, CO2pc = CO2pc, CH4pc = CH4pc, CO2cum = CO2cum, CH4cum = CH4cum,
              CO2gdp = CO2gdp, CH4gdp = CH4gdp, ok = !is.na(pop) && pop >= MIN_POP))
gdp_years <- range(d$year[d$has_gdp])   # first and last year with any GDP value, shown in the chart

e <- tibble(x = 0, y = 0) |> e_charts(x) |> e_line(y)   # placeholder, the real chart is built by the script below
e$x$opts$graphic <- list(type = "text", left = 0, bottom = 6, style = list(text = caption, fill = "#5D7571", fontSize = 11))

e <- e |> htmlwidgets::onRender("
  function(el, x, d) {
    var chart = echarts.getInstanceByDom(el);
    var q = new URLSearchParams(location.search); if (q.get('birth')) d.birth = +q.get('birth');
    var embed = q.get('embed') === '1';
    el.style.position = 'relative';
    var SIDE = 230;   // sidebar width in px
    var css = document.createElement('style');
    css.textContent = `
      .c3 { font-family: Inter, system-ui, sans-serif; color: #173E38; }
      .c3-top { position: absolute; top: 8px; left: 0; right: 0; z-index: 5; display: flex; flex-wrap: wrap; gap: 12px; align-items: flex-end; }
      .c3 label.f { display: block; font-size: 12px; font-weight: 600; margin: 0 0 3px 2px; }
      .c3 input[type=number], .c3 select, .c3 input[type=search] { font: 600 14px Inter, system-ui, sans-serif; height: 34px; padding: 0 10px; color: #173E38;
                              background: #F7F8F3; border: 2px solid #117B73; border-radius: 10px; }
      .c3 input[type=number] { width: 88px; }
      .c3 button { font: 700 13px Inter, system-ui, sans-serif; height: 34px; padding: 0 14px; color: #fff; background: #117B73; border: 0; border-radius: 10px; cursor: pointer; }
      .c3 button:hover { background: #0D5F59; }
      .c3-side { position: absolute; z-index: 5; left: 0; top: 66px; bottom: 28px; width: ${SIDE}px; display: flex; flex-direction: column;
                 border: 1px solid #C9DACF; border-radius: 12px; background: #F7F8F3; overflow: hidden; }
      .c3-side .head { padding: 8px; border-bottom: 1px solid #DCE8E0; }
      .c3-side input[type=search] { width: 100%; box-sizing: border-box; height: 30px; font-size: 13px; }
      .c3-side .tools { display: flex; gap: 6px; margin-top: 6px; }
      .c3-side .tools button { height: 26px; padding: 0 10px; font-size: 12px; }
      .c3-side .count { font-size: 12px; margin-top: 6px; color: #48625E; }
      .c3-side .note { font-size: 11px; margin-top: 2px; color: #6B837E; }
      .c3-side .list { overflow-y: auto; flex: 1; padding: 2px 0; }
      .c3-side .item { display: flex; align-items: center; gap: 8px; padding: 3px 10px; font-size: 13px; cursor: pointer; user-select: none; }
      .c3-side .item:hover { background: #E4EFE8; }
      .c3-side .item.on { font-weight: 700; background: #DDEBE3; }
      .c3-side .rk { width: 24px; text-align: right; color: #6B837E; font-size: 11px; flex: none; }
      .c3-side .nm { flex: 1; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
      .c3-side .vl { color: #6B837E; font-size: 11px; flex: none; }
      .c3-side .dot { width: 10px; height: 10px; border-radius: 50%; flex: none; border: 1px solid #A9C9B8; background: #fff; }
    `;
    document.head.appendChild(css);

    var yr0 = d.first, yr1 = d.last;
    var state = {birth: d.birth, gas: 'CO2', measure: 'total', mode: 'year', countries: [], custom: false, filter: ''};
    var byName = {}; d.countries.forEach(function(c) { byName[c.name] = c; });
    var colorOf = {};

    function mk(tag, attrs, text) {
      var n = document.createElement(tag);
      Object.keys(attrs || {}).forEach(function(k) { n.setAttribute(k, attrs[k]); });
      if (text) n.textContent = text;
      return n;
    }
    function field(label, ctl) { var w = mk('div'); w.appendChild(mk('label', {class: 'f'}, label)); w.appendChild(ctl); return w; }

    // top controls
    var root = mk('div', {class: 'c3'});
    var top = mk('div', {class: 'c3-top'});
    var inBirth = mk('input', {type: 'number', min: yr0, max: yr1, value: state.birth});
    var selGas = mk('select'); ['CO2', 'CH4'].forEach(function(g) { selGas.appendChild(mk('option', {value: g}, g)); });
    var selMeasure = mk('select');
    [['total', 'Total emissions'], ['pc', 'Emissions per person'], ['cum', 'Cumulative emissions'], ['gdp', 'Emissions per GDP']].forEach(function(m) { selMeasure.appendChild(mk('option', {value: m[0]}, m[1])); });
    var selMode = mk('select');
    // View options depend on the measure: a cumulative measure is already a running total, and summing ratios (per GDP) makes no sense
    function fillModes() {
      selMode.innerHTML = '';
      var opts = state.measure === 'cum' ? [['cum', 'Running total since 1850']]
               : state.measure === 'gdp' ? [['year', 'Per year']]
               : [['year', 'Per year'], ['total', 'Running total since birth']];
      opts.forEach(function(m) { selMode.appendChild(mk('option', {value: m[0]}, m[1])); });
      selMode.disabled = opts.length === 1;
      selMode.value = effMode();
    }
    function effMode() { return state.measure === 'cum' ? 'cum' : state.measure === 'gdp' ? 'year' : state.mode; }
    var birthField = field('From', inBirth);
    if (embed) birthField.style.display = 'none';
    top.appendChild(birthField); top.appendChild(field('Gas', selGas)); top.appendChild(field('Measure', selMeasure)); top.appendChild(field('View', selMode));
    root.appendChild(top);

    // sidebar: every country, ranked by the chosen measure, tick to show or hide its line
    var side = mk('div', {class: 'c3-side'});
    var head = mk('div', {class: 'head'});
    var inFind = mk('input', {type: 'search', placeholder: 'Find a country'});
    var tools = mk('div', {class: 'tools'});
    var btnTop = mk('button', {title: 'Show the 5 largest again'}, 'Top 5');
    var btnClear = mk('button', {title: 'Hide all lines'}, 'Clear');
    tools.appendChild(btnTop); tools.appendChild(btnClear);
    var count = mk('div', {class: 'count'});
    var note = mk('div', {class: 'note'});
    head.appendChild(inFind); head.appendChild(tools); head.appendChild(count); head.appendChild(note);
    var list = mk('div', {class: 'list'});
    side.appendChild(head); side.appendChild(list); root.appendChild(side);
    el.appendChild(root);

    // Measures: total (Gt per year), pc (tonnes per person), cum (Gt, running total since 1850), gdp (kg per constant-2015 US$).
    // value of one country in year index i, or null when the data has no value (null is never treated as zero for cum and gdp)
    function key() { return state.measure === 'total' ? state.gas : state.gas + state.measure; }
    function raw(c, i) { var v = c[key()][i]; return typeof v === 'number' ? v : null; }
    function val(c, i) {
      var v = raw(c, i);
      if (state.measure === 'total') return (v || 0) / 1000;    // missing counts as zero, as before
      if (state.measure === 'pc') return v || 0;
      return v === null ? null : (state.measure === 'cum' ? v / 1000 : v);
    }
    function series(name) {
      var c = byName[name], out = [], run = 0, m = effMode();
      for (var i = 0; i < d.years.length; i++) {
        var y = d.years[i]; if (y < state.birth) continue;
        var v = val(c, i);
        if (m === 'total') { run += v; v = run; }               // running total since birth (total and per person only)
        out.push([y, v === null ? null : +v.toFixed(state.measure === 'gdp' ? 4 : 3)]);
      }
      return out;
    }
    // every country with its ranking value, largest first: lifetime sum (total, per person), cumulative total in the last year (cum),
    // or the average over the years that have GDP data (gdp). Countries with no data are listed last, with s = null.
    function ranking() {
      var yrs = d.years.filter(function(y) { return y >= state.birth; }).length, need = Math.min(5, yrs);
      var tot = d.countries.map(function(c) {
        var s = 0, n = 0, i;
        if (state.measure === 'cum') { var v = val(c, d.years.length - 1); s = v; n = v === null ? 0 : 1; }
        else for (i = 0; i < d.years.length; i++) if (d.years[i] >= state.birth) { var x = val(c, i); if (x !== null) { s += x; n++; } }
        if (state.measure === 'gdp') s = n ? s / n : null;
        return {name: c.name, s: n ? s : null, ok: c.ok && (state.measure !== 'gdp' || n >= need)};
      });
      tot.sort(function(a, b) { return (b.s === null ? -Infinity : b.s) - (a.s === null ? -Infinity : a.s); });
      return tot;
    }
    function topN(n, rk) {
      return rk.filter(function(t) { return state.measure === 'total' || state.measure === 'cum' ? t.s !== null : t.ok; })
               .slice(0, n).map(function(t) { return t.name; });
    }
    function colorFor(n) {
      if (colorOf[n]) return colorOf[n];
      var used = {}; Object.keys(colorOf).forEach(function(k) { if (state.countries.indexOf(k) >= 0) used[colorOf[k]] = true; });
      var free = d.palette.filter(function(c) { return !used[c]; });
      colorOf[n] = free.length ? free[0] : 'hsl(' + ((Object.keys(colorOf).length * 47) % 360) + ', 55%, 42%)';
      return colorOf[n];
    }
    function fmtVal(s) {
      if (s === null) return 'no data';
      if (state.measure === 'pc') return Math.round(s).toLocaleString() + ' t';
      if (state.measure === 'gdp') return s.toFixed(2) + ' kg/$';
      return (s >= 10 ? Math.round(s) : s.toFixed(2)) + ' Gt';
    }
    function toggle(n) {
      state.custom = true;
      var i = state.countries.indexOf(n);
      if (i >= 0) { state.countries.splice(i, 1); delete colorOf[n]; } else { state.countries.push(n); }
      render();
    }
    var SOURCE = 'Data: PRIMAP-hist v2.2, Global Carbon Budget, EDGAR. Excludes land use. CH4 at GWP100 = 27.9.';
    function captionText() {
      if (state.measure === 'cum') return SOURCE + ' Cumulative since 1850.';
      if (state.measure === 'gdp') return 'Emissions: PRIMAP-hist v2.2, Global Carbon Budget, EDGAR (excludes land use; CH4 at GWP100 = 27.9). GDP: World Bank, constant 2015 US$, ' +
        d.gdpFirst + '–' + d.gdpLast + '. Years without GDP data are left blank, not counted as zero.';
      return d.caption;
    }
    function render() {
      var rk = ranking();
      if (!state.custom) { state.countries = topN(5, rk); colorOf = {}; }
      state.countries.forEach(colorFor);

      // sidebar rows
      var keepScroll = list.scrollTop;
      list.innerHTML = '';
      var f = state.filter.toLowerCase();
      rk.forEach(function(t, idx) {
        if (f && t.name.toLowerCase().indexOf(f) < 0) return;
        var on = state.countries.indexOf(t.name) >= 0;
        var row = mk('div', {class: 'item' + (on ? ' on' : ''), title: (on ? 'Click to hide ' : 'Click to show ') + t.name});
        var dot = mk('span', {class: 'dot'}); if (on) { dot.style.background = colorOf[t.name]; dot.style.borderColor = colorOf[t.name]; }
        row.appendChild(dot);
        row.appendChild(mk('span', {class: 'rk'}, String(idx + 1)));
        row.appendChild(mk('span', {class: 'nm'}, t.name));
        row.appendChild(mk('span', {class: 'vl'}, fmtVal(t.s)));
        row.addEventListener('click', function() { toggle(t.name); });
        list.appendChild(row);
      });
      list.scrollTop = keepScroll;
      count.textContent = state.countries.length + ' of ' + d.countries.length + ' countries shown';
      var M = state.measure, m = effMode();
      note.textContent = M === 'pc' ? 'Ranked by tonnes per person summed over your lifetime'
        : M === 'cum' ? 'Ranked by total emitted since 1850, to ' + yr1
        : M === 'gdp' ? 'Ranked by average since ' + Math.max(state.birth, d.gdpFirst) + ' (years with GDP data)'
        : 'Ranked by total emitted since ' + state.birth;

      var gasName = state.gas === 'CO2' ? 'CO2' : 'CH4 (as CO2e)', gasUnit = state.gas === 'CO2' ? 'CO2' : 'CO2e';
      var worldTotal = 0, sel = 0, last = d.years.length - 1;
      d.countries.forEach(function(c) {
        if (M === 'cum') { worldTotal += c[state.gas + 'cum'][last] || 0; return; }
        for (var i = 0; i < d.years.length; i++) if (d.years[i] >= state.birth) worldTotal += c[state.gas][i] || 0;
      });
      state.countries.forEach(function(n) {
        var c = byName[n];
        if (M === 'cum') { sel += c[state.gas + 'cum'][last] || 0; return; }
        for (var i = 0; i < d.years.length; i++) if (d.years[i] >= state.birth) sel += c[state.gas][i] || 0;
      });
      var yrs = d.years.filter(function(y) { return y >= state.birth; }).length;
      var lead = state.countries[0] ? byName[state.countries[0]] : null, leadAvg = 0, leadN = 0;
      if (lead) for (var j = 0; j < d.years.length; j++) if (d.years[j] >= state.birth) {
        if (M === 'pc') leadAvg += (lead[state.gas + 'pc'][j] || 0) / yrs;
        if (M === 'gdp') { var g = raw(lead, j); if (g !== null) { leadAvg += g; leadN++; } }
      }
      var sub;
      if (!state.countries.length) sub = 'Tick a country in the list to start';
      else if (M === 'pc') sub = state.countries[0] + ' averaged ' + leadAvg.toFixed(1) + ' t per person per year since ' + state.birth +
                (state.custom ? '' : '; default ranking covers countries with at least 1 million people');
      else if (M === 'cum') sub = 'Everything emitted since 1850, shown from ' + state.birth + '. The ' + state.countries.length + ' countries shown account for ' +
                Math.round(100 * sel / worldTotal) + '% of the world’s ' + Math.round(worldTotal / 1000) + ' Gt of ' + state.gas + ' to ' + yr1;
      else if (M === 'gdp') sub = (leadN ? state.countries[0] + ' emitted ' + (leadAvg / leadN).toFixed(2) + ' kg per US$ of GDP on average. ' : '') +
                'GDP data cover ' + Math.max(state.birth, d.gdpFirst) + '–' + d.gdpLast + (state.custom ? '' : '; countries with 1 million+ people');
      else sub = 'The ' + state.countries.length + ' countries shown emitted ' + Math.round(100 * sel / worldTotal) +
                '% of all ' + state.gas + ' since ' + state.birth + ' (' + Math.round(worldTotal / 1000) + ' Gt)';
      var title = M === 'cum' ? 'Cumulative emissions of ' + gasName + ' by country, since 1850'
        : M === 'gdp' ? 'Emissions of ' + gasName + ' per US$ of GDP by country, per year'
        : 'Emissions of ' + gasName + (M === 'pc' ? ' per person' : '') + ' by country, ' + (m === 'total' ? 'running total since ' + state.birth : 'per year');
      var yName = M === 'cum' ? 'Gt ' + gasUnit + ' (cumulative since 1850)'
        : M === 'gdp' ? 'kg ' + gasUnit + ' per US$ of GDP (constant 2015)'
        : (M === 'pc' ? 'Tonnes per person ' : 'Gt ') + gasUnit + (m === 'year' ? ' per year' : ' (running total)');
      var tipUnit = M === 'pc' ? ' t per person' : M === 'gdp' ? ' kg per US$' : ' Gt';
      var capW = Math.max(200, chart.getWidth() - SIDE - 40);
      chart.setOption({
        title: {text: title, subtext: sub, left: SIDE + 20, top: 66, textStyle: {fontSize: 16}, subtextStyle: {fontSize: 12}},
        color: state.countries.map(function(n) { return colorOf[n]; }),
        grid: {top: 140, right: 150, bottom: 60, left: SIDE + 80},
        tooltip: {trigger: 'axis', valueFormatter: function(v) { return typeof v === 'number' ? v.toLocaleString() + tipUnit : 'no data'; }},
        legend: {show: false},
        graphic: {type: 'text', left: SIDE + 20, bottom: 6, style: {text: captionText(), width: capW, overflow: 'break', fill: '#5D7571', fontSize: 11, fontFamily: 'Inter, system-ui, sans-serif'}},
        xAxis: {type: 'value', min: state.birth, max: yr1, splitLine: {show: false}, axisLabel: {formatter: function(v) { return String(v); }, hideOverlap: true}},
        yAxis: {type: 'value', min: 0, name: yName, nameLocation: 'middle', nameGap: 52},
        series: state.countries.map(function(n) {
          return {name: n, type: 'line', data: series(n), symbol: 'none', lineStyle: {width: 3}, connectNulls: false,
                  endLabel: {show: true, formatter: '{a}', fontSize: 13}, labelLayout: {moveOverlap: 'shiftY'}};
        })
      }, true);
    }
    btnTop.addEventListener('click', function() { state.custom = false; render(); });
    btnClear.addEventListener('click', function() { state.custom = true; state.countries = []; colorOf = {}; render(); });
    inFind.addEventListener('input', function() { state.filter = inFind.value.trim(); render(); });
    inBirth.addEventListener('change', function() {
      var v = Math.round(+inBirth.value); if (!(v >= yr0 && v <= yr1)) { inBirth.value = state.birth; return; }
      state.birth = v; render();
    });
    selGas.addEventListener('change', function() { state.gas = selGas.value; render(); });
    selMeasure.addEventListener('change', function() { state.measure = selMeasure.value; fillModes(); render(); });
    selMode.addEventListener('change', function() { state.mode = selMode.value; render(); });
    var rt; window.addEventListener('resize', function() { clearTimeout(rt); rt = setTimeout(render, 150); });   // re-wrap the source note to the new width
    fillModes();
    render();
  }
", data = list(years = years, countries = country_js, birth = BIRTH, first = FIRST_YEAR, last = LAST_YEAR, palette = as.list(palette), caption = caption,
                gdpFirst = gdp_years[1], gdpLast = gdp_years[2]))

dir.create("charts/d_scrollytelling", showWarnings = FALSE, recursive = TRUE)
save_echart(e, "charts/d_scrollytelling/03_countries_lifetime.html")
