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
  # The map fills the chart. Margins are set in the browser (layout() in onRender), which keeps the map's
  # proportions at any width and leaves room at the top for the title.
  top = 56, bottom = 4, left = 4, right = 4,
  itemStyle = list(areaColor = "#d9d9d9", borderColor = "#ffffff", borderWidth = 0.3),   # grey = no data
  emphasis = list(disabled = TRUE),         # hover shows the tooltip only, the color stays
  select = list(disabled = TRUE),
  label = list(show = FALSE)
))
p_int$x$opts$title <- list(text = "CO₂ emissions by country", left = "center", top = 16,
                           textStyle = list(fontSize = 20, fontWeight = 600, color = "#173E38"))
p_int$x$opts$tooltip <- list(trigger = "item", textStyle = list(fontSize = 13, fontFamily = "Inter, system-ui, sans-serif"))
p_int$x$opts$textStyle <- list(fontFamily = "Inter, system-ui, sans-serif")   # the site font for all chart text
p_int$x$opts$backgroundColor <- "#ffffff"
# The source note is plain text under the map on the page (added in onRender); it is drawn into the PNG only on download.

# Do not let htmlwidgets stretch the chart to the browser window: the page sizes the map itself (layout() below).
p_int$sizingPolicy <- htmlwidgets::sizingPolicy(defaultWidth = "100%", defaultHeight = 500, browser.fill = FALSE, padding = 0)

p_int <- p_int |>
  onRender("
    function(el, x, d) {
      var chart = echarts.getInstanceByDom(el);
      // The widget's own resize hook sizes the chart to the whole page; keep the chart at the size of its own box instead.
      var rawResize = chart.resize.bind(chart);
      chart.resize = function() { rawResize({width: el.clientWidth, height: el.clientHeight}); };

      // ---- Styles. Greens come from the site palette (forest #173E38, teal #117B73, sage #A9C9B8). ----
      var css = document.createElement('style');
      css.textContent = `
        html, body { margin: 0; padding: 0; }
        body { background: #fff; }
        .ym { --forest: #173E38; --teal: #117B73; --sage: #A9C9B8; --mist: #EAF3EE; --line: #CFE0D6; --ink: #304B47; --muted: #6B7F79;
              font-family: Inter, system-ui, sans-serif; color: var(--ink); font-size: 13px; line-height: 1.4;
              box-sizing: border-box; width: 100%; padding: 8px 8px 10px; }
        .ym *, .ym *::before, .ym *::after { box-sizing: border-box; }
        .ym button, .ym select, .ym input { font-family: inherit; }
        /* Toolbar: metric dropdown on the left, Download PNG on the right; wraps when narrow */
        .ym-tb { display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 8px 12px; margin-bottom: 4px; }
        .ym-pick { display: flex; align-items: center; gap: 8px; min-width: 0; }
        .ym-pick label { font-size: 12px; font-weight: 500; color: var(--muted); white-space: nowrap; }
        .ym-sel { position: relative; min-width: 0; }
        .ym-sel::after { content: '\\u25BE'; position: absolute; right: 10px; top: 50%; transform: translateY(-50%);
                         color: var(--teal); font-size: 14px; pointer-events: none; }
        .ym select { appearance: none; -webkit-appearance: none; font-size: 13px; font-weight: 500; color: var(--forest);
                     height: 32px; padding: 0 30px 0 10px; max-width: 100%; background: #fff; border: 1px solid var(--sage);
                     border-radius: 6px; cursor: pointer; transition: background .15s, border-color .15s; }
        .ym select:hover { background: var(--mist); border-color: var(--teal); }
        .ym select:focus-visible, .ym button:focus-visible, .ym input:focus-visible, .ym-bar:focus-visible
          { outline: 2px solid var(--teal); outline-offset: 2px; }
        .ym button { font-size: 13px; font-weight: 500; height: 32px; padding: 0 12px; border-radius: 6px; cursor: pointer;
                     white-space: nowrap; transition: background .15s, border-color .15s, color .15s; }
        .ym-btn2 { color: var(--forest); background: var(--mist); border: 1px solid var(--sage); }
        .ym-btn2:hover { background: #DCEBE2; border-color: var(--teal); }
        .ym-btn2:active { background: var(--sage); }
        .ym-btn1 { color: #fff; background: var(--teal); border: 1px solid var(--teal); }
        .ym-btn1:hover { background: #0E6962; border-color: #0E6962; }
        .ym-btn1:active, .ym-btn1.on { background: var(--forest); border-color: var(--forest); }
        /* Map stage: the chart fills the width; its height is set in JS from the map's aspect ratio */
        .ym-stage { position: relative; width: 100%; }
        .ym-stage > div:first-child { max-width: 100%; }
        .ym-zoom { position: absolute; right: 6px; z-index: 5; display: flex; flex-direction: column; gap: 4px; }
        .ym .ym-zoom button { width: 28px; height: 28px; padding: 0; font-size: 17px; line-height: 1; color: var(--forest);
                              background: rgba(255,255,255,.92); border: 1px solid var(--sage); }
        .ym .ym-zoom button:hover { background: var(--mist); border-color: var(--teal); }
        .ym .ym-zoom button:active { background: var(--sage); }
        /* Legend (Find similar emitters), horizontal under the map */
        .ym-lg { max-width: 720px; margin: 8px auto 0; }
        .ym-lg-head { display: flex; flex-wrap: wrap; align-items: center; justify-content: center; gap: 2px 8px; margin-bottom: 6px; }
        .ym-lg-title { font-size: 13px; font-weight: 600; color: var(--forest); }
        .ym-lg-help { font-size: 12px; color: var(--muted); }
        .ym-unit { font-size: 12px; font-weight: 500; color: var(--forest); }
        .ym-info { position: relative; display: inline-flex; }
        .ym .ym-info button { width: 18px; height: 18px; padding: 0; border-radius: 50%; font-size: 11px; font-weight: 600;
                              font-style: italic; font-family: Georgia, serif; line-height: 1; color: var(--teal);
                              background: #fff; border: 1px solid var(--sage); }
        .ym .ym-info button:hover { background: var(--mist); }
        .ym-tip { display: none; position: absolute; left: -6px; top: calc(100% + 6px); z-index: 20; width: 250px; max-width: 80vw;
                  padding: 8px 10px; font-size: 12px; line-height: 1.4; color: var(--ink); background: #fff;
                  border: 1px solid var(--sage); border-radius: 6px; box-shadow: 0 2px 8px rgba(23,62,56,.12); }
        .ym-info:hover .ym-tip, .ym-info:focus-within .ym-tip { display: block; }
        .ym-bar { position: relative; height: 14px; border-radius: 4px; cursor: ew-resize; touch-action: pan-y;
                  border: 1px solid rgba(23,62,56,.18); }
        .ym-handle { display: none; position: absolute; top: -5px; bottom: -5px; width: 0; border-left: 3px solid var(--hl);
                     transform: translateX(-1.5px); pointer-events: none; box-shadow: 0 0 0 1px rgba(255,255,255,.9); }
        .ym-ticks { position: relative; height: 20px; margin-top: 3px; font-size: 11px; color: var(--muted); }
        .ym-tick { position: absolute; top: 0; padding-top: 5px; white-space: nowrap; }
        .ym-tick::before { content: ''; position: absolute; top: 0; left: var(--tx, 50%); height: 4px; border-left: 1px solid #9DB3AA; }
        .ym-out { font-size: 12px; text-align: center; margin-top: 2px; min-height: 1.45em; color: var(--ink); }
        /* Timeline row: Play, year, slider */
        .ym-tl { display: flex; flex-wrap: wrap; align-items: center; gap: 8px 12px; margin-top: 10px; }
        .ym .ym-play { min-width: 84px; }
        .ym-yr { min-width: 56px; text-align: center; font-size: 14px; font-weight: 600; color: var(--forest); background: var(--mist);
                 border: 1px solid var(--sage); border-radius: 6px; padding: 4px 10px; font-variant-numeric: tabular-nums; }
        .ym-range { flex: 1 1 220px; display: flex; align-items: center; gap: 8px; min-width: 0; }
        .ym-ends { font-size: 11px; color: var(--muted); font-variant-numeric: tabular-nums; }
        .ym input[type=range] { -webkit-appearance: none; appearance: none; flex: 1; min-width: 0; height: 6px; border-radius: 3px;
                                background: var(--line); cursor: pointer; margin: 0; }
        .ym input[type=range]::-webkit-slider-thumb { -webkit-appearance: none; width: 18px; height: 18px; border-radius: 50%;
                                background: #fff; border: 3px solid var(--teal); box-shadow: 0 1px 3px rgba(23,62,56,.25); }
        .ym input[type=range]::-moz-range-thumb { width: 12px; height: 12px; border-radius: 50%; background: #fff;
                                border: 3px solid var(--teal); box-shadow: 0 1px 3px rgba(23,62,56,.25); }
        .ym input[type=range]:active::-webkit-slider-thumb { border-color: var(--forest); }
        .ym-src { margin: 10px 0 0; font-size: 11px; line-height: 1.4; color: var(--muted); }
        @media (max-width: 520px) {
          .ym-out { min-height: 2.9em; }
          .ym-unit { flex-basis: 100%; text-align: center; }
        }
      `;
      document.head.appendChild(css);
      el.style.setProperty('--hl', d.highlight);   // highlight color, used by the marker on the legend bar

      function make(tag, cls, text) {
        var n = document.createElement(tag);
        if (cls) n.className = cls;
        if (text) n.textContent = text;
        return n;
      }
      var SRC = 'Source: PRIMAP-hist v2.2 (to 2018), OWID / Global Carbon Budget (2019\\u20132024). Grey = no data.';

      // ---- Page structure: toolbar, map (with zoom), legend, timeline, source ----
      var root = make('div', 'ym');
      el.parentNode.insertBefore(root, el);
      root.style.setProperty('--hl', d.highlight);
      var tb = make('div', 'ym-tb');
      var stage = make('div', 'ym-stage');
      root.appendChild(tb); root.appendChild(stage);
      stage.appendChild(el);                       // the chart now lives inside the stage; its height is set by layout()
      el.style.width = '100%';

      // Toolbar
      var pick = make('div', 'ym-pick');
      var selLabel = make('label', '', 'Show:');
      var selWrap = make('div', 'ym-sel');
      var sel = make('select');
      selLabel.htmlFor = sel.id = 'metric-select';
      d.labels.forEach(function(l, i) { var o = document.createElement('option'); o.value = i; o.text = l; sel.appendChild(o); });
      selWrap.appendChild(sel); pick.appendChild(selLabel); pick.appendChild(selWrap);
      var dl = make('button', 'ym-btn2', '\\u2193 Download PNG'); dl.title = 'Download the map as a PNG image';
      tb.appendChild(pick); tb.appendChild(dl);

      // Zoom buttons, upper-right corner of the map
      var zoomBox = make('div', 'ym-zoom');
      var zoomIn  = make('button', '', '+');        zoomIn.title  = 'Zoom in';  zoomIn.setAttribute('aria-label', 'Zoom in');
      var zoomOut = make('button', '', '\\u2212'); zoomOut.title = 'Zoom out'; zoomOut.setAttribute('aria-label', 'Zoom out');
      zoomBox.appendChild(zoomIn); zoomBox.appendChild(zoomOut);
      stage.appendChild(zoomBox);

      // Legend: Find similar emitters (hover or drag along the bar; countries near that value turn yellow)
      var lg = make('div', 'ym-lg');
      var head = make('div', 'ym-lg-head');
      head.appendChild(make('span', 'ym-lg-title', 'Find similar emitters'));
      head.appendChild(make('span', 'ym-lg-help', 'Hover or drag along the bar.'));
      var info = make('span', 'ym-info');
      var infoBtn = make('button', '', 'i'); infoBtn.type = 'button'; infoBtn.setAttribute('aria-label', 'How to use the legend');
      info.appendChild(infoBtn);
      info.appendChild(make('span', 'ym-tip',
        'This bar is the map legend. Hover over it, drag along it, or use the arrow keys: ' +
        'countries with about the same emissions as that point light up in yellow.'));
      head.appendChild(info);
      var unitLab = make('span', 'ym-unit');
      head.appendChild(unitLab);
      var bar = make('div', 'ym-bar'), ticks = make('div', 'ym-ticks'), handle = make('div', 'ym-handle');
      bar.appendChild(handle);
      bar.tabIndex = 0;
      bar.setAttribute('role', 'slider');
      bar.setAttribute('aria-label', 'Find countries with similar emissions');
      var out = make('div', 'ym-out');
      lg.appendChild(head); lg.appendChild(bar); lg.appendChild(ticks); lg.appendChild(out);
      root.appendChild(lg);

      // Timeline: Play, selected year, slider
      var tl = make('div', 'ym-tl');
      var play = make('button', 'ym-btn1 ym-play', '\\u25B6 Play'); play.setAttribute('aria-label', 'Play through the years');
      var lab = make('div', 'ym-yr');
      var rangeBox = make('div', 'ym-range');
      var rng = make('input');
      rng.type = 'range'; rng.min = 0; rng.max = d.years.length - 1; rng.step = 1;
      rng.value = d.years.indexOf(d.defaultYear); rng.setAttribute('aria-label', 'Year');
      rangeBox.appendChild(make('span', 'ym-ends', d.years[0]));
      rangeBox.appendChild(rng);
      rangeBox.appendChild(make('span', 'ym-ends', d.years[d.years.length - 1]));
      tl.appendChild(play); tl.appendChild(lab); tl.appendChild(rangeBox);
      root.appendChild(tl);

      // Source note
      root.appendChild(make('p', 'ym-src', SRC));

      function fmt(v, m) {
        if (m === 2) return v.toLocaleString(undefined, {maximumFractionDigits: 2});
        return v >= 100 ? Math.round(v).toLocaleString() : v.toLocaleString(undefined, {maximumFractionDigits: 1});
      }

      // ---- Colors: the R color stops (positions on the sqrt scale, 0 to 1), interpolated in RGB (map scale unchanged) ----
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
      var hits = {};
      function recolor() {
        var m = +sel.value, yi = +rng.value, row = d.values[d.metrics[m]][yi];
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
      chart.setOption({tooltip: {confine: true, formatter: function(p) {
        var name = d.names[p.name] || p.name, year = d.years[+rng.value];
        return '<b>' + name + '</b><br>' + year + '<br>' + (p.data && p.data.tip ? p.data.tip : 'No data');
      }}});

      // ---- Responsive layout: the map keeps its Equal Earth proportions at any container width ----
      var RATIO = 2.18;       // width / height of the map shapes (Equal Earth, no Antarctica)
      var titleH = 54;
      function layout() {
        var w = stage.clientWidth;
        if (!w) return;
        var fs = w >= 700 ? 20 : (w >= 520 ? 17 : 15);
        titleH = w >= 700 ? 52 : (w >= 520 ? 46 : 56);
        el.style.height = Math.round(titleH + Math.min((w - 8) / RATIO, 620) + 4) + 'px';   // capped so the map never outgrows a laptop screen
        chart.setOption({
          title: {top: 10, textStyle: {fontSize: fs, width: Math.max(120, w - 80), overflow: 'break', lineHeight: Math.round(fs * 1.3)}},
          series: [{top: titleH, bottom: 4, left: 4, right: 4}]
        });
        chart.resize();
        zoomBox.style.top = (titleH + 2) + 'px';
        drawTicks();
      }

      // One update function reads BOTH controls every time.
      var curM = 0, curUnit = '';
      function update() {
        var m = +sel.value, yi = +rng.value, year = d.years[yi];
        lab.textContent = year;
        var pct = yi / (d.years.length - 1) * 100;   // filled part of the slider track
        rng.style.background = 'linear-gradient(to right, #117B73 ' + pct + '%, #CFE0D6 ' + pct + '%)';
        // Per-capita is capped (see cap_p in R): values above zmax get the darkest colour, so say so in the legend title.
        curUnit = d.units[m] + (d.capped[m] ? ' (scale capped at ' + d.zmax[m] + ')' : '');
        curM = m;
        chart.setOption({title: {text: d.labels[m] + ' by country, ' + year}});
        drawBar();
        showSimilar();   // recolors the map, keeping the highlight in step when the year or metric changes
      }

      // Legend bar and ticks for the current metric, on the same sqrt scale as the map colors.
      function drawBar() {
        var m = curM;
        unitLab.textContent = curUnit;
        bar.style.background = 'linear-gradient(to right, ' +   // same stops as the map, so the sharp break matches
          d.stops[m].col.map(function(c, i) { return c + ' ' + (d.stops[m].pos[i] * 100) + '%'; }).join(', ') + ')';
        drawTicks();
      }
      function drawTicks() {
        var m = curM, w = bar.clientWidth || 300, gap = 64 / w * 100;   // keep labels about 64 px apart
        ticks.innerHTML = '';
        var top = Math.sqrt(d.zmax[m]), last = -100;
        d.tickVals[m].forEach(function(v, i) {
          var p = Math.sqrt(v) / top * 100;
          if (p > 100 || p - last < gap) return;   // off the bar, or too close to the label before it
          last = p;
          var t = make('div', 'ym-tick', d.tickText[m][i]);
          t.style.left = p + '%';
          if (p < 4)       { t.style.transform = 'none'; t.style.setProperty('--tx', '0'); }
          else if (p > 96) { t.style.transform = 'translateX(-100%)'; t.style.setProperty('--tx', '100%'); }
          else             { t.style.transform = 'translateX(-50%)'; }
          ticks.appendChild(t);
        });
      }

      // pos: 0 (left end of the bar) to 1 (right end), or null when nothing is picked.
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
        handle.style.left = (pos * 100) + '%';
        bar.setAttribute('aria-valuenow', Math.round(picked));
        var names = found.slice(0, 6).map(function(i) { return d.names[d.iso[i]]; }).join(', ');
        out.innerHTML = '';
        out.appendChild(make('b', '', 'About ' + fmt(picked, m) + ' ' + d.units[m] + ': '));
        out.appendChild(document.createTextNode(found.length === 0 ? 'no countries' :
          names + (found.length > 6 ? ' and ' + (found.length - 6) + ' more' : '')));
        recolor();
      }
      function pickAt(e) {
        var r = bar.getBoundingClientRect();
        pos = Math.min(1, Math.max(0, (e.clientX - r.left) / r.width));
        showSimilar();
      }
      var dragging = false;
      bar.addEventListener('pointerdown', function(e) { dragging = true; bar.setPointerCapture(e.pointerId); pickAt(e); });
      bar.addEventListener('pointermove', pickAt);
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
      function stopPlay() { clearInterval(timer); timer = null; play.textContent = '\\u25B6 Play'; play.classList.remove('on'); }
      play.addEventListener('click', function() {
        if (timer) { stopPlay(); return; }
        if (+rng.value >= d.years.length - 1) rng.value = 0;
        play.textContent = '\\u275A\\u275A Pause'; play.classList.add('on');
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

      // ---- Download button: saves the map (with its title and the source note) as a PNG ----
      // The source note lives under the map on the page, so it is drawn into the image only while exporting.
      dl.addEventListener('click', function() {
        var m = +sel.value, year = d.years[+rng.value], a = document.createElement('a');
        var w = el.clientWidth, h = el.clientHeight, extra = 24;
        chart.setOption({animation: false, graphic: [{id: 'src', type: 'text', left: 8, bottom: 6,
          style: {text: SRC, fill: '#6B7F79', fontSize: 10, fontFamily: 'Inter, system-ui, sans-serif'}}],
          series: [{bottom: extra + 4}]});
        rawResize({width: w, height: h + extra});
        a.href = chart.getDataURL({type: 'png', pixelRatio: 2, backgroundColor: '#fff'});
        chart.setOption({graphic: [{id: 'src', $action: 'remove'}], series: [{bottom: 4}]});
        rawResize({width: w, height: h});
        chart.setOption({animation: true});
        a.download = 'map_' + d.metrics[m] + '_' + year + '.png';
        a.click();
      });

      // ---- Keep the layout in step with the container, and tell the page how tall this embed is ----
      var lastW = 0;
      function post() {
        if (window.parent === window) return;
        var h = Math.ceil(root.getBoundingClientRect().height);
        window.parent.postMessage({ymapHeight: h}, '*');
      }
      if (window.parent !== window) document.documentElement.style.overflowY = 'hidden';
      if (window.ResizeObserver) {
        new ResizeObserver(function() {
          var w = stage.clientWidth;
          if (w !== lastW) { lastW = w; layout(); }
          post();
        }).observe(root);
      } else {
        window.addEventListener('resize', function() { layout(); post(); });
      }

      update();
      layout();
      post();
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
