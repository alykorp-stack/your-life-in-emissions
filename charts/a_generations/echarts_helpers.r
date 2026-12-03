# Shared helpers for the interactive (echarts4r) charts.
#
# Sourced by every chart script:  source("charts/a_generations/echarts_helpers.r")
#   save_echart()    saves a widget as standalone HTML, with the Inter font (use_inter())
#   add_buttons()    adds zoom in, zoom out and Download PNG buttons (same look as the choropleth's)

library(echarts4r)
library(htmlwidgets)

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
  widget <- use_inter(widget)
  if (!rmarkdown::pandoc_available()) {
    Sys.setenv(RSTUDIO_PANDOC = file.path(dirname(Sys.which("quarto")), "tools"))
  }
  saveWidget(widget, file.path(getwd(), path), selfcontained = TRUE)
  unlink(sub("[.]html$", "_files", path), recursive = TRUE)   # saveWidget leaves this behind on Windows
}

# Zoom works on the first x axis (the chart's dataZoom component); download saves the chart as a PNG.
add_buttons <- function(widget, filename) {
  onRender(widget, paste0("
    function(el) {
      var chart = echarts.getInstanceByDom(el);
      var css = document.createElement('style');
      css.textContent = `
        .ctl { font-family: Inter, system-ui, sans-serif; }
        .ctl-top { position: absolute; top: 12px; right: 20px; z-index: 5; display: flex; flex-wrap: wrap;
                   justify-content: flex-end; align-items: flex-end; gap: 10px; max-width: calc(100% - 40px); }
        .ctl button { font: 700 15px Inter, system-ui, sans-serif; height: 46px; min-width: 46px; padding: 0 16px; color: #fff;
                      background: #117B73; border: 0; border-radius: 12px; cursor: pointer;
                      box-shadow: 0 2px 6px rgba(17, 123, 115, 0.35); transition: background .15s, transform .05s; }
        .ctl button:hover { background: #0E6962; }
        .ctl button:active { transform: translateY(1px); }
        .ctl button:focus-visible { outline: 3px solid #117B73; outline-offset: 2px; }
        .ctl .zoom { font-size: 24px; line-height: 1; padding: 0; width: 46px; }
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
      var zoomOut = make('zoom', '\\u2212', 'Zoom out');
      var zoomIn  = make('zoom', '+', 'Zoom in');
      var dl      = make('', '\\u2193  Download PNG', 'Download the chart as a PNG image');
      [zoomOut, zoomIn, dl].forEach(function(n) { top.appendChild(n); });
      el.appendChild(top);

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
