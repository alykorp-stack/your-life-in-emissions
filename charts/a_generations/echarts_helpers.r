# Shared helpers for the interactive (echarts4r) charts.
#
# Sourced by every chart script:  source("charts/a_generations/echarts_helpers.r")
#   save_echart()    saves a widget as standalone HTML, with the Inter font (use_inter())
#   add_download()   adds a small Download PNG icon button (charts without zoom buttons)
#   add_buttons()    adds zoom in, zoom out and a Download PNG icon button (same look as the choropleth's)

library(echarts4r)
library(htmlwidgets)

# ---- One look for every control on the site (buttons, downloads, dropdowns, inputs, toggles, sliders) ----
# Injected into every chart page by save_echart() (and the choropleth, which saves directly). The chart scripts only
# position their controls; they must not restyle them. Variants: button.sq = square icon button (zoom), .seg = toggle group.
CONTROLS_CSS <- "
  :root { --ui-forest: #173E38; --ui-teal: #117B73; --ui-teal-dark: #0E6962; --ui-mist: #EAF3EE; --ui-mist-dark: #DCEBE2;
          --ui-sage: #A9C9B8; --ui-line: #CFE0D6; --ui-h: 30px; --ui-r: 8px; }
  button, select, input[type=number], input[type=search] { box-sizing: border-box; height: var(--ui-h); margin: 0;
    font: 700 13px Inter, system-ui, sans-serif; border-radius: var(--ui-r); }
  button { padding: 0 12px; color: #fff; background: var(--ui-teal); border: 2px solid var(--ui-teal); cursor: pointer; white-space: nowrap;
           box-shadow: 0 1px 3px rgba(17, 123, 115, 0.25); transition: background .15s, border-color .15s, transform .05s; }
  button:hover { background: var(--ui-teal-dark); border-color: var(--ui-teal-dark); }
  button:active { transform: translateY(1px); }
  button.sq { width: var(--ui-h); padding: 0; font-size: 18px; line-height: 1; }
  select, input[type=number], input[type=search] { padding: 0 10px; color: var(--ui-forest); font-weight: 600; background-color: var(--ui-mist);
    border: 2px solid var(--ui-teal); box-shadow: 0 1px 3px rgba(17, 123, 115, 0.12); transition: background-color .15s; }
  select { appearance: none; -webkit-appearance: none; cursor: pointer; padding-right: 28px; background-repeat: no-repeat;
    background-position: right 10px center; background-size: 10px 7px;
    background-image: url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='12' height='8' viewBox='0 0 12 8'%3E%3Cpath d='M1 1l5 5 5-5' fill='none' stroke='%23117B73' stroke-width='2' stroke-linecap='round' stroke-linejoin='round'/%3E%3C/svg%3E\"); }
  select:hover, input[type=number]:hover, input[type=search]:hover { background-color: var(--ui-mist-dark); }
  input[type=number] { width: 84px; }
  button:focus-visible, select:focus-visible, input:focus-visible { outline: 3px solid var(--ui-teal); outline-offset: 2px; }
  label { display: block; margin: 0 0 3px 2px; font: 600 12px Inter, system-ui, sans-serif; color: var(--ui-forest); }
  .seg, .chart-toggle { display: inline-flex; height: var(--ui-h); box-sizing: border-box; overflow: hidden; border: 2px solid var(--ui-teal);
    border-radius: var(--ui-r); background: var(--ui-mist); }
  .seg button, .chart-toggle button { height: calc(var(--ui-h) - 4px); border: 0; border-radius: 0; box-shadow: none;
    color: var(--ui-forest); background: var(--ui-mist); }
  .seg button + button, .chart-toggle button + button { border-left: 2px solid var(--ui-teal); }
  .seg button:hover, .chart-toggle button:hover { background: var(--ui-mist-dark); }
  .seg button[aria-pressed=true], .chart-toggle button[aria-pressed=true] { background: var(--ui-teal); color: #fff; }
  .seg button:focus-visible, .chart-toggle button:focus-visible { outline-offset: -3px; }
  input[type=range] { -webkit-appearance: none; appearance: none; height: 6px; margin: 0; border-radius: 3px; background: var(--ui-line); cursor: pointer; }
  input[type=range]::-webkit-slider-thumb { -webkit-appearance: none; width: 18px; height: 18px; border-radius: 50%; background: #fff;
    border: 3px solid var(--ui-teal); box-shadow: 0 1px 3px rgba(23, 62, 56, .25); cursor: pointer; }
  input[type=range]::-moz-range-thumb { width: 12px; height: 12px; border-radius: 50%; background: #fff;
    border: 3px solid var(--ui-teal); box-shadow: 0 1px 3px rgba(23, 62, 56, .25); cursor: pointer; }
  input[type=range]:active::-webkit-slider-thumb { border-color: var(--ui-forest); }
  .ui-badge, .ym-yr, .rk-year, .period-years, .c5 .val { display: inline-flex; align-items: center; justify-content: center; box-sizing: border-box;
    height: var(--ui-h); padding: 0 10px; margin: 0; min-width: 56px; font: 700 13px Inter, system-ui, sans-serif; font-variant-numeric: tabular-nums;
    color: var(--ui-forest); background: var(--ui-mist); border: 2px solid var(--ui-teal); border-radius: var(--ui-r); }
  @media (max-width: 600px), (pointer: coarse) { :root { --ui-h: 38px; } }   /* larger touch targets on phones and tablets */
"

# Adds the shared control styles to a widget's page.
add_controls_css <- function(widget) htmlwidgets::prependContent(widget, htmltools::tags$style(htmltools::HTML(CONTROLS_CSS)))

# Inter is the site font, used by every chart. The chart HTML loads it from Google Fonts (as the site does).
FONT_FAMILY <- "Inter, system-ui, sans-serif"
FONT_CSS    <- "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap"

# Loads Inter into the page, then redraws: chart text is drawn on a canvas, which does not update by itself when a
# web font arrives. The resize event also reaches charts that redraw themselves on resize.
.load_font_js <- paste0("
  function(el) {
    var chart = window.echarts && echarts.getInstanceByDom(el);
    var redraw = function() { if (chart) chart.resize(); window.dispatchEvent(new Event('resize')); };
    var link = document.getElementById('inter-font');
    if (!link) {
      link = document.createElement('link');
      link.id = 'inter-font'; link.rel = 'stylesheet'; link.href = '", FONT_CSS, "';
      document.head.appendChild(link);
    }
    link.addEventListener('load', function() {
      Promise.all(['400', '600', '700'].map(function(w) { return document.fonts.load(w + ' 12px Inter'); })).then(redraw);
    });
  }")

# Adds Inter to the free-standing text set in R (captions): echarts themes do not reach graphic elements.
.inter_graphic <- function(g) {
  if (is.null(g)) return(g)
  if (!is.null(names(g))) g <- list(g)   # a single element
  lapply(g, \(el) {
    # [["font"]], not $font: $ would partially match fontSize
    if (identical(el$type, "text") && is.null(el$style[["font"]])) el$style$fontFamily <- FONT_FAMILY
    el
  })
}

# Every echarts chart in the project goes through save_echart(), so Inter is set here once:
# a theme gives all chart text Inter (it survives charts that reset their options with setOption(..., true)).
use_inter <- function(widget) {
  theme <- list(textStyle = list(fontFamily = FONT_FAMILY), tooltip = list(textStyle = list(fontFamily = FONT_FAMILY)))
  widget <- e_theme_custom(widget, as.character(jsonlite::toJSON(theme, auto_unbox = TRUE)))
  widget$x$opts$graphic <- .inter_graphic(widget$x$opts$graphic)
  onRender(widget, .load_font_js)
}

# Hover tooltips on event lines show the event's description, looked up by its label.
.lifetime_tooltip <- function(events) {
  lookup <- jsonlite::toJSON(as.list(setNames(events$description, events$label)), auto_unbox = TRUE)
  JS(paste0("function(p) { var d = ", lookup, "; return '<b>' + p.name + '</b><br>' + (d[p.name] || ''); }"))
}

# selfcontained = TRUE needs pandoc; use the copy bundled with Quarto if none is on the PATH
save_echart <- function(widget, path) {
  widget <- add_controls_css(use_inter(widget))
  if (!rmarkdown::pandoc_available()) {
    Sys.setenv(RSTUDIO_PANDOC = file.path(dirname(Sys.which("quarto")), "tools"))
  }
  saveWidget(widget, file.path(getwd(), path), selfcontained = TRUE)
  unlink(sub("[.]html$", "_files", path), recursive = TRUE)   # saveWidget leaves this behind on Windows
}

# Download PNG icon button for charts that have no zoom/toolbar of their own. Top right corner of the chart, same look as the
# other controls (CONTROLS_CSS). Hidden when the chart is embedded in the scrollytelling page (URL contains embed=1).
add_download <- function(widget, filename) {
  onRender(widget, paste0("
    function(el) {
      if (new URLSearchParams(location.search).get('embed') === '1') return;
      var chart = echarts.getInstanceByDom(el);
      el.style.position = 'relative';
      var dl = document.createElement('button');
      dl.type = 'button'; dl.className = 'sq';
      // Font Awesome download glyph, inline so the chart page needs no icon font
      dl.innerHTML = `<svg viewBox='0 0 512 512' width='14' height='14' fill='currentColor' aria-hidden='true' focusable='false'><path d='M288 32c0-17.7-14.3-32-32-32s-32 14.3-32 32V274.7l-73.4-73.4c-12.5-12.5-32.8-12.5-45.3 0s-12.5 32.8 0 45.3l128 128c12.5 12.5 32.8 12.5 45.3 0l128-128c12.5-12.5 12.5-32.8 0-45.3s-32.8-12.5-45.3 0L288 274.7V32zM64 352c-35.3 0-64 28.7-64 64v32c0 35.3 28.7 64 64 64H448c35.3 0 64-28.7 64-64V416c0-35.3-28.7-64-64-64H346.5l-45.3 45.3c-25 25-65.5 25-90.5 0L165.5 352H64zm368 56a24 24 0 1 1 0 48 24 24 0 1 1 0-48z'/></svg>`;
      dl.style.display = 'inline-flex'; dl.style.alignItems = 'center'; dl.style.justifyContent = 'center';
      dl.title = 'Download PNG'; dl.setAttribute('aria-label', 'Download PNG');
      dl.style.cssText = 'position:absolute; top:8px; right:8px; z-index:6;';
      dl.addEventListener('click', function() {
        var a = document.createElement('a');
        a.href = chart.getDataURL({type: 'png', pixelRatio: 2, backgroundColor: '#fff'});
        a.download = '", filename, ".png';
        a.click();
      });
      el.appendChild(dl);
    }
  "))
}

# Zoom works on the first x axis (the chart's dataZoom component); download saves the chart as a PNG.
add_buttons <- function(widget, filename) {
  onRender(widget, paste0("
    function(el) {
      var chart = echarts.getInstanceByDom(el);
      var css = document.createElement('style');
      css.textContent = `
        .ctl-top { position: absolute; top: 12px; right: 8px; z-index: 5; display: flex; flex-wrap: wrap;
                   justify-content: flex-end; align-items: flex-end; gap: 10px; max-width: calc(100% - 40px); }
      `;
      document.head.appendChild(css);
      el.style.position = 'relative';

      function make(cls, text, title) {
        var b = document.createElement('button');
        if (cls) b.className = cls;
        b.textContent = text; b.title = title; b.setAttribute('aria-label', title);
        return b;
      }
      var top = document.createElement('div');
      top.className = 'ctl ctl-top';
      var zoomOut = make('sq', '\\u2212', 'Zoom out');
      var zoomIn  = make('sq', '+', 'Zoom in');
      var dl      = make('sq', '', 'Download PNG');
      dl.innerHTML = `<svg viewBox='0 0 512 512' width='14' height='14' fill='currentColor' aria-hidden='true' focusable='false'><path d='M288 32c0-17.7-14.3-32-32-32s-32 14.3-32 32V274.7l-73.4-73.4c-12.5-12.5-32.8-12.5-45.3 0s-12.5 32.8 0 45.3l128 128c12.5 12.5 32.8 12.5 45.3 0l128-128c12.5-12.5 12.5-32.8 0-45.3s-32.8-12.5-45.3 0L288 274.7V32zM64 352c-35.3 0-64 28.7-64 64v32c0 35.3 28.7 64 64 64H448c35.3 0 64-28.7 64-64V416c0-35.3-28.7-64-64-64H346.5l-45.3 45.3c-25 25-65.5 25-90.5 0L165.5 352H64zm368 56a24 24 0 1 1 0 48 24 24 0 1 1 0-48z'/></svg>`; dl.style.display = 'inline-flex'; dl.style.alignItems = 'center'; dl.style.justifyContent = 'center';
      dl.style.position = 'absolute'; dl.style.top = '8px'; dl.style.right = '8px'; dl.style.zIndex = '6';   // same corner spot as on every other chart
      [zoomOut, zoomIn].forEach(function(n) { top.appendChild(n); });
      el.appendChild(top); el.appendChild(dl);

      // Zoom narrows the year axis around its centre; zooming back out stops at the full range.
      function setZoom(f) {
        var z = chart.getOption().dataZoom[0], mid = (z.start + z.end) / 2;
        var half = Math.min(100, (z.end - z.start) * f) / 2;
        var lo = Math.max(0, mid - half), hi = Math.min(100, mid + half);
        chart.dispatchAction({type: 'dataZoom', start: lo, end: hi});
      }
      zoomIn.addEventListener('click', function() { setZoom(1 / 1.5); });
      zoomOut.addEventListener('click', function() { setZoom(1.5); });

      dl.addEventListener('click', function() {
        var a = document.createElement('a');
        a.href = chart.getDataURL({type: 'png', pixelRatio: 2, backgroundColor: '#fff'});
        a.download = '", filename, ".png';
        a.click();
      });
    }
  "))
}
