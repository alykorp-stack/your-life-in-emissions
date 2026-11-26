# World map of emissions by country.
#
# Choropleth for one year with a metric choice (annual, cumulative, per capita). Needs a world geometry file joined on iso_code, the one non-CSV input.
# Data: data/emissions_country_year.csv, data/raw/natural_earth/ne_50m_admin_0_countries.geojson (Natural Earth, saved in the project)
# Run from the project root:  Rscript charts/b_countries_now/02_choropleth.r
# Saves: charts/b_countries_now/02_choropleth.png (static) and charts/b_countries_now/02_choropleth.html (interactive)
#
# Step 1: static ggplot (my-dataviz house style), saved as a PNG.
# Step 2: interactive echarts4r version of the same chart, saved as standalone HTML.
#         echarts map (Equal Earth) on iso_code with a year slider and metric dropdown. The static version is a single year with sf + geom_sf.
#         The HTML is one file with simplified world shapes inside it, so the map draws offline.

# sf reads the world boundaries. If a package is missing: install.packages(c("sf", "echarts4r", "htmlwidgets"))
library(tidyverse)
library(cowplot)
library(sf)
library(echarts4r)
library(htmlwidgets)
source("charts/a_generations/echarts_helpers.r")   # .load_font_js: loads the Inter font
library(ltc)

# Map colors: a two-part scale from the ltc "alger" and "dora" palettes.
#   Below the break (most countries): greens, light to dark. A pale tint of alger's sage, alger's sage, dora's
#     teal-grey, alger's dark teal, and a deeper shade of that dark teal. The tint and shade stretch the ramp
#     (lightness 89 to 18 instead of 78 to 35) so differences between countries are easier to see.
#   Above the break (the biggest emitters): reds, light to dark. Dora's orange, alger's terracotta, dora's crimson,
#     dora's plum.
# The break is set per metric in `metrics` below (3,000 Mt for annual emissions); the color jumps from dark green
# to orange there. Used by the static map, the interactive map and the "Find similar emitters" bar, so all three match.
dora   <- as.character(ltc("dora"))
alger  <- as.character(ltc("alger"))
mix    <- function(col, with, amount) colorRampPalette(c(col, with))(101)[round(amount * 100) + 1]
greens <- c(mix(alger[3], "white", 0.5), alger[3], dora[1], alger[2], mix(alger[2], "black", 0.45))
warms  <- c(dora[4], alger[5], dora[3], dora[2])
# Yellow "Find similar emitters" highlight: stands out against both the greens and the oranges.
highlight_color <- "#efb306"

# Color stops for a scale from 0 to zmax with the break at brk. Positions are on the sqrt scale the map uses,
# so they match where values sit on the color bar. The reds start a hair after the greens end, which makes a sharp
# step at the break (ggplot drops stops at exactly the same position, so they cannot be equal).
# brk = NA: no break, the greens alone span the whole scale (used for per capita).
color_stops <- function(brk, zmax) {
  if (is.na(brk)) return(list(pos = seq(0, 1, length.out = length(greens)), col = greens))
  p <- sqrt(brk / zmax)
  list(pos = c(seq(0, p, length.out = length(greens)), seq(p + 1e-6, 1, length.out = length(warms))),
       col = c(greens, warms))
}

# Paths are relative to the project root, so fail early with a clear message if run from somewhere else.
if (!file.exists("data/emissions_country_year.csv")) {
  stop("Run this script from the project root: Rscript charts/b_countries_now/02_choropleth.r")
}

# ---- Data (shared by both steps) ----
emissions <- read_csv("data/emissions_country_year.csv", show_col_types = FALSE)
groups    <- read_csv("data/country_groups.csv", show_col_types = FALSE)

# Keep individual countries only (drops World, regions, income groups), so nothing is double-counted.
country_codes <- groups |> filter(!is_aggregate) |> pull(iso_code)
countries <- emissions |> filter(iso_code %in% country_codes)

# World boundaries: Natural Earth 50m countries, downloaded once from
# https://github.com/nvkelso/natural-earth-vector (public domain) and kept in data/raw/natural_earth/.
# 50m (not 110m) so small states like Singapore, Malta and Bahrain have a shape.
# ISO_A3 is -99 for France and Norway, so we use ISO_A3_EH, which fills them in.
# Natural Earth codes South Sudan as SDS; our data uses the ISO code SSD.
# Two uninhabited Australian territories (Indian Ocean Ter. "IOA", Ashmore and Cartier Is. "ATC") also carry "AUS".
# We drop those two shapes so Australia's emissions are not repeated by the join (merging shapes with
# st_union() instead leaves stripes across the map). The check below stops the script if any other code repeats.
# Shapes with no ISO code (-99: Northern Cyprus, Somaliland, Kosovo, Siachen) have no emissions rows and are dropped.
world <- st_read("data/raw/natural_earth/ne_50m_admin_0_countries.geojson", quiet = TRUE) |>
  mutate(iso_code = if_else(ISO_A3_EH == "SDS", "SSD", ISO_A3_EH)) |>
  filter(!iso_code %in% c("-99", "ATA"),             # Antarctica has no emissions data and takes up map space
         !ADM0_A3 %in% c("IOA", "ATC")) |>
  select(iso_code, name = NAME, geometry)
stopifnot(!anyDuplicated(world$iso_code))

default_year <- 2024

# ---- Step 1: static ggplot ----
map_data <- world |>
  left_join(filter(countries, year == default_year), by = "iso_code")

# Check the ISO codes: emitters in the data that did not find a shape on the map.
unmatched <- countries |>
  filter(year == default_year, !iso_code %in% world$iso_code) |>
  arrange(desc(co2_mt))
message("Countries with data but no shape on the map: ", nrow(unmatched))
if (nrow(unmatched) > 0) message("  largest: ", unmatched$country[1], ", ", round(unmatched$co2_mt[1]), " Mt")
# The join must not add or repeat rows.
stopifnot(nrow(map_data) == nrow(world))
message("Map shapes with no emissions data (drawn grey): ", sum(is.na(map_data$co2_mt)))

# Same color range and break as the interactive map's annual view (see payload$zmax below).
static_zmax  <- signif(max(countries$co2_mt, na.rm = TRUE), 3)
static_stops <- color_stops(3000, static_zmax)

p_map <- ggplot(map_data) +
  geom_sf(aes(fill = co2_mt), color = "white", linewidth = 0.1) +
  # sqrt scale so mid-sized emitters stay visible next to China and the US; green below 3,000 Mt, orange above
  scale_fill_gradientn(
    colors = static_stops$col, values = static_stops$pos, limits = c(0, static_zmax), oob = scales::squish,
    trans = "sqrt", na.value = "#d9d9d9",
    breaks = c(100, 1000, 3000, 10000), labels = scales::comma,
    name = "Mt CO\u2082",
    guide = guide_colorbar(barwidth = 10, barheight = 0.5, title.position = "top")
  ) +
  coord_sf(crs = "+proj=eqearth", expand = FALSE) +   # Equal Earth: true country areas
  labs(
    title    = paste0("Annual CO\u2082 emissions by country, ", default_year),
    subtitle = "Million tonnes of CO\u2082 per year. Grey = no data.",
    caption  = "Source: PRIMAP-hist v2.2 (to 2018), OWID / Global Carbon Budget (2019\u20132024). Boundaries: Natural Earth."
  ) +
  theme_map(font_size = 10) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.caption = element_text(size = 7, color = "grey40", hjust = 0),
    legend.position = "bottom",
    legend.justification = "left",
    plot.margin = margin(8, 8, 8, 8)
  )

ggsave("charts/b_countries_now/02_choropleth.png", p_map, width = 8, height = 5, bg = "white")

# ---- Step 2: interactive echarts4r ----
# An echarts map series draws the countries; a little JavaScript (onRender) adds the year slider and metric dropdown.
# Both controls call one update function that reads BOTH current values, so changing one never resets the other.
# Country colors are worked out in the browser from the same color stops as the static map (no echarts visualMap),
# so the sharp green/orange break and the yellow "similar emitters" highlight are exact.

# Metrics: column name, label, unit shown on hover.
# cap_p: the colour scale tops out at this quantile of the values. Per-capita has a few extreme outliers
# (up to 515 t per person), so it is capped at the 99.5th percentile; those countries get the darkest colour.
# brk: where the color switches from the green ramp to orange (the biggest emitters are above it).
#      NA = greens only, no orange (per capita).
metrics <- tribble(
  ~key,            ~label,                               ~unit,                   ~cap_p, ~brk,
  "co2_mt",        "Annual emissions",                   "Mt CO₂",           1,      3000,
  "co2_cum",       "Cumulative emissions (1850–)", "Mt CO₂",           1,      100000,
  "co2_per_capita","Per-capita emissions",               "t CO₂ per person", 0.995,  NA_real_
)
# Legend tick values per metric (the colour scale is a sqrt scale, like the static map). Each includes the break, if any.
tick_values <- list(
  co2_mt         = c(0, 100, 1000, 3000, 10000),
  co2_cum        = c(0, 10000, 50000, 100000, 250000),
  co2_per_capita = c(0, 1, 5, 8, 20)
)
stopifnot(map2_lgl(tick_values, metrics$brk, \(v, b) is.na(b) || b %in% v))

# World shapes for the browser, simplified to about 0.05 degrees (~5 km): small states keep a shape and the file
# stays small. Same steps as charts/e_home/03_world_map.r. The shapes are stored in the HTML, so the map works offline.
# st_simplify warns that lon/lat tolerances are in degrees; that is what we want here, so the warning is muted.
sf_use_s2(FALSE)   # simplify in degrees, keeping shared borders intact
world_simple <- world |>
  st_simplify(dTolerance = 0.05, preserveTopology = TRUE) |>
  suppressWarnings() |>
  filter(!st_is_empty(geometry))
geo_file <- tempfile(fileext = ".geojson")
# 2 decimals (~1 km) is plenty at world scale and roughly halves the file
st_write(world_simple |> select(iso_code), geo_file, quiet = TRUE, layer_options = "COORDINATE_PRECISION=2")
geo_json <- jsonlite::read_json(geo_file)
# Rounding can collapse a tiny part of a state into a line (saved as a LineString or GeometryCollection);
# echarts only draws polygons, so keep the polygon parts and drop the rest.
geo_json$features <- lapply(geo_json$features, function(f) {
  g <- f$geometry
  if (identical(g$type, "GeometryCollection")) {
    polys <- Filter(\(x) x$type %in% c("Polygon", "MultiPolygon"), g$geometries)
    as_multi <- lapply(polys, \(x) if (x$type == "Polygon") list(x$coordinates) else x$coordinates)
    f$geometry <- list(type = "MultiPolygon", coordinates = do.call(c, as_multi))
  } else if (!(g$type %in% c("Polygon", "MultiPolygon"))) {
    f$geometry <- list(type = "Polygon", coordinates = list())
  }
  f
})

years     <- sort(unique(countries$year))
iso_codes <- sort(intersect(unique(countries$iso_code), world_simple$iso_code))   # countries that have a shape

# Hover names: the data's country names, and Natural Earth's name for shapes with no data.
names_by_iso <- countries |> distinct(iso_code, country) |> filter(!duplicated(iso_code))
shape_names  <- world_simple |> st_drop_geometry() |>
  left_join(names_by_iso, by = "iso_code") |>
  mutate(label = coalesce(country, name))

# One years x countries matrix per metric. Missing values stay NA (shown grey), never 0.
make_matrix <- function(col) {
  countries |>
    filter(iso_code %in% iso_codes) |>
    select(iso_code, year, value = all_of(col)) |>
    complete(year = years, iso_code = iso_codes) |>
    arrange(year, iso_code) |>
    pull(value) |>
    matrix(nrow = length(years), ncol = length(iso_codes), byrow = TRUE) |>
    signif(4) |>
    (\(m) lapply(seq_len(nrow(m)), \(i) m[i, ]))()
}
# Colour range per metric is fixed across all years, so the slider is comparable over time.
zmax  <- map2_dbl(metrics$key, metrics$cap_p, \(k, p) signif(quantile(countries[[k]], p, na.rm = TRUE), 3))
stops <- map2(metrics$brk, zmax, color_stops)

payload <- list(
  years     = years,
  iso       = iso_codes,
  names     = as.list(setNames(shape_names$label, shape_names$iso_code)),
  metrics   = metrics$key,
  labels    = metrics$label,
  units     = metrics$unit,
  defaultYear = default_year,
  zmax      = zmax,
  capped    = metrics$cap_p < 1,
  tickVals  = unname(tick_values),
  tickText  = map(tick_values, \(v) format(v, big.mark = ",", scientific = FALSE, trim = TRUE)) |> unname(),
  values    = setNames(map(metrics$key, make_matrix), metrics$key),
  stops     = stops,   # per metric: color stops for the map and the color bar on the left
  highlight = highlight_color
)

# Equal Earth projection (Savric, Patterson and Jenny 2018), as in the static map: true country areas.
# echarts calls project() for every point and unproject() to turn a screen point back into lon/lat (inverted by
# Newton's method). y is flipped because screen y grows downwards.
equal_earth <- list(
  project = JS("function(pt) {
    var A1 = 1.340264, A2 = -0.081106, A3 = 0.000893, A4 = 0.003796, M = Math.sqrt(3) / 2;
    var l = pt[0] * Math.PI / 180, t = Math.asin(M * Math.sin(pt[1] * Math.PI / 180)), t2 = t * t, t6 = t2 * t2 * t2;
    return [l * Math.cos(t) / (M * (A1 + 3 * A2 * t2 + t6 * (7 * A3 + 9 * A4 * t2))),
            -t * (A1 + A2 * t2 + t6 * (A3 + A4 * t2))];
  }"),
  unproject = JS("function(pt) {
    var A1 = 1.340264, A2 = -0.081106, A3 = 0.000893, A4 = 0.003796, M = Math.sqrt(3) / 2;
    var y = -pt[1], t = y, t2, t6, fy, fpy;
    for (var i = 0; i < 12; i++) {
      t2 = t * t; t6 = t2 * t2 * t2;
      fy  = t * (A1 + A2 * t2 + t6 * (A3 + A4 * t2)) - y;
      fpy = A1 + 3 * A2 * t2 + t6 * (7 * A3 + 9 * A4 * t2);
      t -= fy / fpy;
      if (Math.abs(fy) < 1e-12) break;
    }
    t2 = t * t; t6 = t2 * t2 * t2;
    var l = M * pt[0] * (A1 + 3 * A2 * t2 + t6 * (7 * A3 + 9 * A4 * t2)) / Math.cos(t);
    return [l * 180 / Math.PI, Math.asin(Math.sin(t) / M) * 180 / Math.PI];
  }")
)

# Start from an empty map series; update() in the browser fills in data, colors and title.
p_int <- tibble(iso_code = iso_codes[1], value = 0) |>
  e_charts(iso_code) |>
  e_map_register("world", geo_json) |>
  e_map(value, map = "world") |>
  e_legend(show = FALSE)

p_int$x$opts$series[[1]] <- modifyList(p_int$x$opts$series[[1]], list(
  nameProperty = "iso_code",
  projection = equal_earth,
  showLegendSymbol = FALSE,                 # otherwise echarts puts a dot on every country
  roam = "move",                            # drag to pan; zoom with the buttons, so the page still scrolls
  # Room for the title (top), the year slider (bottom) and the control column (left).
  top = 56, bottom = 95, left = 212, right = 10,
  itemStyle = list(areaColor = "#d9d9d9", borderColor = "#ffffff", borderWidth = 0.3),   # grey = no data
  emphasis = list(disabled = TRUE),         # hover shows the tooltip only, the color stays
  select = list(disabled = TRUE),
  label = list(show = FALSE)
))
p_int$x$opts$title <- list(text = "CO₂ emissions by country", left = "center", top = 16,
                           textStyle = list(fontSize = 22, fontWeight = 700, color = "#1f2a37"))
p_int$x$opts$tooltip <- list(trigger = "item", textStyle = list(fontSize = 13, fontFamily = "Inter, system-ui, sans-serif"))
p_int$x$opts$textStyle <- list(fontFamily = "Inter, system-ui, sans-serif")   # the site font for all chart text
p_int$x$opts$backgroundColor <- "#ffffff"
# Source note under the map, at the map's left edge.
p_int$x$opts$graphic <- list(list(type = "text", left = 212, bottom = 76,
  style = list(text = "Source: PRIMAP-hist v2.2 (to 2018), OWID / Global Carbon Budget (2019–2024). Grey = no data.",
               fill = "#666666", fontSize = 10, fontFamily = "Inter, system-ui, sans-serif")))

p_int <- p_int |>
  onRender("
    function(el, x, d) {
      var chart = echarts.getInstanceByDom(el);

      // ---- Styles for the custom controls ----
      var css = document.createElement('style');
      css.textContent = `
        .ctl { font-family: Inter, system-ui, sans-serif; color: #1e3a5f; }
        /* Download button: small, on the right, level with the title */
        .ctl-top { position: absolute; top: 18px; right: 16px; z-index: 5; display: flex; flex-direction: column; align-items: flex-end; }
        .ctl.ctl-top button { height: 26px; min-width: 0; padding: 0 10px; font-size: 12px; box-shadow: none; }
        .ctl-label { display: block; font-size: 13px; font-weight: 600; margin: 0 0 5px 4px; }
        .sel-wrap { position: relative; }
        .sel-wrap::after { content: '\\u25BE'; position: absolute; right: 14px; top: 50%; transform: translateY(-50%);
                           color: #2b6cb0; font-size: 18px; pointer-events: none; }
        /* White controls with a thin blue border */
        .ctl select { appearance: none; -webkit-appearance: none; font: 600 15px Inter, system-ui, sans-serif; color: #1e3a5f;
                      padding: 8px 36px 8px 12px; width: 100%; height: 42px; background: #fff;
                      border: 1px solid #2b6cb0; border-radius: 4px; cursor: pointer; transition: background .15s; }
        .ctl select:hover { background: #f2f7fd; }
        .ctl select:focus-visible, .ctl button:focus-visible, .ctl input:focus-visible { outline: 3px solid #93c5fd; outline-offset: 2px; }
        .ctl button { font: 700 15px Inter, system-ui, sans-serif; height: 46px; min-width: 46px; padding: 0 16px; color: #2b6cb0;
                      background: #fff; border: 1px solid #2b6cb0; border-radius: 4px; cursor: pointer;
                      box-shadow: 0 1px 3px rgba(43, 108, 176, 0.15); transition: background .15s, transform .05s; }
        .ctl button:hover { background: #f2f7fd; }
        .ctl button:active { transform: translateY(1px); }
        /* Zoom buttons: 32 px, about 30% smaller than the other buttons (46 px) */
        .ctl .zoom { font-size: 18px; line-height: 1; padding: 0; width: 32px; height: 32px; min-width: 32px; border-radius: 4px; }
        .zoom-row { display: flex; align-items: center; gap: 8px; margin-top: 8px; justify-content: flex-end; }
        .zoom-row .ctl-label { margin: 0 4px 0 0; }
        /* Year slider starts at the map edge (series left 212), so the left control column can run full height */
        .ctl-bottom { position: absolute; left: 212px; right: 24px; bottom: 24px; z-index: 5; display: flex;
                      align-items: center; gap: 14px; }
        .ctl .play { min-width: 112px; }   /* same width for Play and Pause, so the slider does not jump */
        .yr { min-width: 80px; text-align: center; font-size: 20px; font-weight: 700; color: #fff; background: #2b6cb0;
              border-radius: 4px; padding: 7px 12px; box-shadow: 0 2px 6px rgba(43, 108, 176, 0.35); }
        .ends { font-size: 13px; font-weight: 600; color: #5b7390; }
        .ctl input[type=range] { -webkit-appearance: none; appearance: none; flex: 1; height: 10px; border-radius: 6px;
                                 background: #cbd5e1; cursor: pointer; margin: 0; }
        .ctl input[type=range]::-webkit-slider-thumb { -webkit-appearance: none; width: 28px; height: 28px; border-radius: 50%;
                                 background: #fff; border: 5px solid #2b6cb0; box-shadow: 0 2px 6px rgba(0, 0, 0, 0.3); }
        .ctl input[type=range]::-moz-range-thumb { width: 18px; height: 18px; border-radius: 50%; background: #fff;
                                 border: 5px solid #2b6cb0; box-shadow: 0 2px 6px rgba(0, 0, 0, 0.3); }
        /* Left column: metric dropdown, the Find similar emitters bar */
        .sim { position: absolute; left: 16px; top: 16px; width: 185px; z-index: 5; }
        .sim-title { font-size: 14px; font-weight: 700; margin: 18px 0 4px; }
        .sim-help { font-size: 12px; line-height: 1.35; color: #44546a; margin: 0 0 10px; }
        .sim-unit { font-size: 12px; font-weight: 600; margin-bottom: 6px; }
        .sim-wrap { display: flex; height: 170px; }
        .sim-bar { position: relative; width: 18px; height: 100%; border-radius: 4px; cursor: ns-resize; touch-action: none; }
        .sim-bar:focus-visible { outline: 3px solid #93c5fd; outline-offset: 2px; }
        .sim-handle { display: none; position: absolute; left: -7px; width: 32px; height: 0; border-top: 3px solid var(--hl);
                      transform: translateY(1.5px); pointer-events: none; }
        .sim-handle::before { content: ''; position: absolute; left: -9px; top: -9px; border: 7px solid transparent;
                              border-left: 9px solid var(--hl); }
        .sim-ticks { position: relative; flex: 1; margin-left: 8px; font-size: 11px; color: #44546a; }
        .sim-tick { position: absolute; left: 0; transform: translateY(50%); white-space: nowrap; }
        .sim-out { font-size: 12px; line-height: 1.35; margin-top: 10px; min-height: 3em; }
      `;
      document.head.appendChild(css);
      el.style.position = 'relative';
      el.style.setProperty('--hl', d.highlight);   // highlight color, used by the marker on the color bar

      function make(tag, cls, text) {
        var n = document.createElement(tag);
        if (cls) n.className = cls;
        if (text) n.textContent = text;
        return n;
      }

      // ---- Controls: the dropdown goes in the left column (built below); download and zoom stay top right ----
      var top = make('div', 'ctl ctl-top');
      var selBox = make('div');
      var selLabel = make('label', 'ctl-label', 'Select what you want to view:');
      var wrap = make('div', 'sel-wrap');
      var sel = make('select');
      selLabel.htmlFor = sel.id = 'metric-select';
      d.labels.forEach(function(l, i) { var o = document.createElement('option'); o.value = i; o.text = l; sel.appendChild(o); });
      wrap.appendChild(sel); selBox.appendChild(selLabel); selBox.appendChild(wrap);
      var zoomOut = make('button', 'zoom', '\\u2212'); zoomOut.title = zoomOut.ariaLabel = 'Zoom out';
      var zoomIn  = make('button', 'zoom', '+');        zoomIn.title  = zoomIn.ariaLabel  = 'Zoom in';
      var dl = make('button', '', '\\u2193  Download PNG'); dl.title = 'Download the map as a PNG image';
      top.appendChild(dl);
      el.appendChild(top);

      // ---- Bottom: play button and year slider under the map ----
      var bottom = make('div', 'ctl ctl-bottom');
      var play = make('button', 'play', '\\u25B6 Play'); play.setAttribute('aria-label', 'Play through the years');
      bottom.appendChild(play);
      var lab = make('div', 'yr');
      var rng = make('input');
      rng.type = 'range'; rng.min = 0; rng.max = d.years.length - 1; rng.step = 1;
      rng.value = d.years.indexOf(d.defaultYear); rng.setAttribute('aria-label', 'Year');
      bottom.appendChild(lab);
      bottom.appendChild(make('span', 'ends', d.years[0]));
      bottom.appendChild(rng);
      bottom.appendChild(make('span', 'ends', d.years[d.years.length - 1]));
      el.appendChild(bottom);

      function fmt(v, m) {
        if (m === 2) return v.toLocaleString(undefined, {maximumFractionDigits: 2});
        return v >= 100 ? Math.round(v).toLocaleString() : v.toLocaleString(undefined, {maximumFractionDigits: 1});
      }

      // ---- Colors: the R color stops (positions on the sqrt scale, 0 to 1), interpolated in RGB ----
      function rgb(hex) { return [1, 3, 5].map(function(i) { return parseInt(hex.substr(i, 2), 16); }); }
      function colorAt(m, t) {
        var s = d.stops[m], i = 0;
        t = Math.min(1, Math.max(0, t));
        while (i < s.pos.length - 2 && t > s.pos[i + 1]) i++;
        var f = (t - s.pos[i]) / (s.pos[i + 1] - s.pos[i]), a = rgb(s.col[i]), b = rgb(s.col[i + 1]);
        f = Math.min(1, Math.max(0, f));
        return 'rgb(' + a.map(function(c, k) { return Math.round(c + (b[k] - c) * f); }).join(',') + ')';
      }

      // Redraw the countries: color by value, yellow for the current 'similar emitters' matches, grey (left out) = no data.
      // The tooltip text is stored on each country, so hovering needs no lookups.
      var hits = {};
      function recolor() {
        var m = +sel.value, yi = +rng.value, year = d.years[yi], row = d.values[d.metrics[m]][yi];
        var top = Math.sqrt(d.zmax[m]), data = [];
        for (var i = 0; i < d.iso.length; i++) {
          var v = row[i];
          if (typeof v !== 'number') continue;
          var hl = hits[d.iso[i]];
          data.push({name: d.iso[i], value: v, tip: fmt(v, m) + ' ' + d.units[m], itemStyle: hl
            ? {areaColor: d.highlight, borderColor: '#8a6400', borderWidth: 0.6}
            : {areaColor: colorAt(m, Math.sqrt(Math.max(v, 0)) / top)}});
        }
        chart.setOption({series: [{data: data}]});
      }
      chart.setOption({tooltip: {formatter: function(p) {
        var name = d.names[p.name] || p.name, year = d.years[+rng.value];
        return '<b>' + name + '</b><br>' + year + '<br>' + (p.data && p.data.tip ? p.data.tip : 'No data');
      }}});

      // One update function reads BOTH controls every time.
      function update() {
        var m = +sel.value, yi = +rng.value, year = d.years[yi];
        lab.textContent = year;
        var pct = yi / (d.years.length - 1) * 100;   // filled part of the slider track
        rng.style.background = 'linear-gradient(to right, #2b6cb0 ' + pct + '%, #cbd5e1 ' + pct + '%)';
        // Per-capita is capped (see cap_p in R): values above zmax get the darkest colour, so say so in the legend title.
        var cbTitle = d.units[m] + (d.capped[m] ? ' (scale capped at ' + d.zmax[m] + ')' : '');
        chart.setOption({title: {text: d.labels[m] + ' by country, ' + year}});
        drawBar(m, cbTitle);
        showSimilar();   // recolors the map, keeping the highlight in step when the year or metric changes
      }

      // ---- Left: 'Similar emitters' color bar. Hover or drag along it; countries near that value turn yellow ----
      var sim = make('div', 'ctl sim');
      sim.appendChild(selBox);
      sim.appendChild(make('div', 'sim-title', 'Find similar emitters'));
      sim.appendChild(make('p', 'sim-help',
        'This bar is the map legend. Hover over it, drag along it, or use the arrow keys: ' +
        'countries with about the same emissions as that point light up in yellow.'));
      var unitLab = make('div', 'sim-unit');
      var barWrap = make('div', 'sim-wrap'), bar = make('div', 'sim-bar'), ticks = make('div', 'sim-ticks');
      var handle = make('div', 'sim-handle');
      bar.appendChild(handle);
      bar.tabIndex = 0;
      bar.setAttribute('role', 'slider');
      bar.setAttribute('aria-label', 'Find countries with similar emissions');
      barWrap.appendChild(bar); barWrap.appendChild(ticks);
      var out = make('div', 'sim-out');
      var zoomRow = make('div', 'zoom-row');
      [make('span', 'ctl-label', 'Zoom'), zoomOut, zoomIn].forEach(function(n) { zoomRow.appendChild(n); });
      [unitLab, barWrap, out].forEach(function(n) { sim.appendChild(n); });
      top.appendChild(zoomRow);   // zoom sits under the download button, top right
      el.appendChild(sim);

      // Legend ticks for the current metric, placed on the same sqrt scale as the map colors.
      function drawBar(m, unitText) {
        unitLab.textContent = unitText;
        bar.style.background = 'linear-gradient(to top, ' +   // same stops as the map, so the sharp break matches
          d.stops[m].col.map(function(c, i) { return c + ' ' + (d.stops[m].pos[i] * 100) + '%'; }).join(', ') + ')';
        ticks.innerHTML = '';
        var top = Math.sqrt(d.zmax[m]), last = -100;
        d.tickVals[m].forEach(function(v, i) {
          var p = Math.sqrt(v) / top * 100;
          if (p > 100 || p - last < 10) return;   // off the bar, or too close to the label below it
          last = p;
          var t = make('div', 'sim-tick', d.tickText[m][i]);
          t.style.bottom = p + '%';
          ticks.appendChild(t);
        });
      }

      // pos: 0 (bottom of the bar) to 1 (top), or null when nothing is picked.
      // A country matches when its color is within BAND of the picked point (the same idea as the home-page map).
      var pos = null, BAND = 0.04;
      function showSimilar() {
        hits = {};
        if (pos === null) {
          handle.style.display = 'none';
          out.textContent = '';
          recolor();
          return;
        }
        var m = +sel.value, yi = +rng.value, row = d.values[d.metrics[m]][yi], top = Math.sqrt(d.zmax[m]);
        var picked = Math.pow(pos * top, 2), found = [];
        for (var i = 0; i < d.iso.length; i++) {
          var v = row[i];
          if (typeof v !== 'number') continue;
          if (Math.abs(Math.min(Math.sqrt(Math.max(v, 0)) / top, 1) - pos) <= BAND) found.push(i);
        }
        found.sort(function(a, b) { return row[b] - row[a]; });
        found.forEach(function(i) { hits[d.iso[i]] = true; });
        handle.style.display = 'block';
        handle.style.bottom = (pos * 100) + '%';
        bar.setAttribute('aria-valuenow', Math.round(picked));
        var names = found.slice(0, 6).map(function(i) { return d.names[d.iso[i]]; }).join(', ');
        out.innerHTML = '';
        out.appendChild(make('b', '', 'About ' + fmt(picked, m) + ' ' + d.units[m] + ': '));
        out.appendChild(document.createTextNode(found.length === 0 ? 'no countries' :
          names + (found.length > 6 ? ' and ' + (found.length - 6) + ' more' : '')));
        recolor();
      }
      function pick(e) {
        var r = bar.getBoundingClientRect();
        pos = Math.min(1, Math.max(0, (r.bottom - e.clientY) / r.height));
        showSimilar();
      }
      var dragging = false;
      bar.addEventListener('pointerdown', function(e) { dragging = true; bar.setPointerCapture(e.pointerId); pick(e); });
      bar.addEventListener('pointermove', pick);
      bar.addEventListener('pointerup', function() { dragging = false; });
      bar.addEventListener('pointerleave', function() { if (!dragging) { pos = null; showSimilar(); } });
      bar.addEventListener('keydown', function(e) {
        var step = {ArrowUp: 0.02, ArrowRight: 0.02, ArrowDown: -0.02, ArrowLeft: -0.02}[e.key];
        if (step === undefined) return;
        e.preventDefault();
        pos = Math.min(1, Math.max(0, (pos === null ? 0.5 : pos) + step));
        showSimilar();
      });
      bar.addEventListener('blur', function() { pos = null; showSimilar(); });
      sel.addEventListener('change', update);
      rng.addEventListener('input', update);

      // ---- Play: steps through the years (same as the home-page map); starts over if already at the end ----
      var timer = null;
      function stopPlay() { clearInterval(timer); timer = null; play.textContent = '\\u25B6 Play'; }
      play.addEventListener('click', function() {
        if (timer) { stopPlay(); return; }
        if (+rng.value >= d.years.length - 1) rng.value = 0;
        play.textContent = '\\u275A\\u275A Pause';
        timer = setInterval(function() {
          if (+rng.value >= d.years.length - 1) { stopPlay(); return; }
          rng.value = +rng.value + 1;
          update();
        }, 150);
      });
      rng.addEventListener('pointerdown', stopPlay);   // grabbing the slider takes over from Play

      // ---- Zoom buttons: change the map zoom; update() never touches it, so zoom survives slider and dropdown ----
      var zoom = 1;
      function setZoom(z) {
        zoom = Math.min(8, Math.max(1, z));
        var opt = {zoom: zoom};
        if (zoom === 1) opt.center = null;   // back to the full-world view
        chart.setOption({series: [opt]});
      }
      zoomIn.addEventListener('click', function() { setZoom(zoom * 1.5); });
      zoomOut.addEventListener('click', function() { setZoom(zoom / 1.5); });

      // ---- Download button: saves the map (with its title and source note) as a PNG ----
      dl.addEventListener('click', function() {
        var m = +sel.value, year = d.years[+rng.value], a = document.createElement('a');
        a.href = chart.getDataURL({type: 'png', pixelRatio: 2, backgroundColor: '#fff'});
        a.download = 'map_' + d.metrics[m] + '_' + year + '.png';
        a.click();
      });

      update();
    }
  ", data = payload) |>
  onRender(.load_font_js)   # loads Inter (charts/a_generations/echarts_helpers.r), then redraws

# Saved directly, not through save_echart(): its theme re-initialises the chart and drops the registered world map
# (see charts/e_home/03_world_map.r). The font is set above instead.
if (!rmarkdown::pandoc_available()) Sys.setenv(RSTUDIO_PANDOC = file.path(dirname(Sys.which("quarto")), "tools"))
saveWidget(p_int, file.path(getwd(), "charts/b_countries_now/02_choropleth.html"), selfcontained = TRUE)
# saveWidget leaves its temporary support folder behind; the HTML file does not use it.
unlink("charts/b_countries_now/02_choropleth_files", recursive = TRUE)
message("HTML size: ", round(file.size("charts/b_countries_now/02_choropleth.html") / 1e6, 1), " MB")
