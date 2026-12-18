# Social card (Open Graph / Twitter preview image) for the site.
# Recreates the homepage hero at 1200x630: title on the left, the lifetime
# emissions chart on the right. Writes images/social_card.png, which
# _quarto.yml points to as website.image.
#
# Run from the project root: Rscript R/social_card.r

g <- read.csv("data/emissions_global_year.csv")
born <- 1988
life <- g[g$year >= born, ]
share <- round(100 * sum(life$co2_mt) / sum(g$co2_mt))

# ---- Chart (same shapes as the homepage hero, sized for the card) ----
W <- 600; H <- 420; padL <- 10; padR <- 10; padT <- 40; padB <- 44
x <- function(yr) padL + (yr - min(g$year)) / (max(g$year) - min(g$year)) * (W - padL - padR)
y <- function(v) H - padB - v / max(g$co2_mt) * (H - padB - padT)
area <- function(d) paste0(
  "M", round(x(d$year[1]), 1), ",", H - padB, " ",
  paste0("L", round(x(d$year), 1), ",", round(y(d$co2_mt), 1), collapse = " "),
  " L", round(x(d$year[nrow(d)]), 1), ",", H - padB, " Z"
)

svg <- paste0(
  '<svg viewBox="0 0 ', W, ' ', H, '" xmlns="http://www.w3.org/2000/svg">',
  '<path d="', area(g), '" class="v-all"/>',
  '<path d="', area(life), '" class="v-life"/>',
  '<line x1="', padL, '" x2="', W - padR, '" y1="', H - padB, '" y2="', H - padB, '" class="v-axis"/>',
  '<text x="', x(1850), '" y="', H - 12, '" class="v-tick" text-anchor="start">1850</text>',
  '<text x="', x(born), '" y="', H - 12, '" class="v-tick v-tick-life" text-anchor="middle">', born, '</text>',
  '<text x="', x(2024), '" y="', H - 12, '" class="v-tick" text-anchor="end">2024</text>',
  '<text x="', x(born) - 12, '" y="', y(g$co2_mt[g$year == born]) - 14, '" class="v-note" text-anchor="end">Born in ', born, '</text>',
  '</svg>'
)

# ---- Card page ----
html <- paste0('<!DOCTYPE html><html><head><meta charset="utf-8">
<link href="https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&display=swap" rel="stylesheet">
<style>
  * { box-sizing: border-box; margin: 0; padding: 0; }
  html, body { width: 1200px; height: 630px; }
  body {
    font-family: Inter, sans-serif; background: #F7F8F3; color: #304B47;
    -webkit-font-smoothing: antialiased; display: flex; flex-direction: column;
  }
  .band { height: 18px; background: #173E38; border-bottom: 5px solid #CF7453; flex: none; }
  .card {
    flex: 1; display: grid; grid-template-columns: 1fr 560px; gap: 36px;
    align-items: center; padding: 0 56px 0 72px;
  }
  .eyebrow {
    font-size: 19px; font-weight: 700; letter-spacing: 0.12em;
    text-transform: uppercase; color: #CF7453; margin-bottom: 18px;
  }
  h1 {
    font-size: 84px; font-weight: 800; line-height: 1.0; letter-spacing: -0.035em;
    color: #173E38; margin-bottom: 24px;
  }
  .sub { font-size: 29px; font-weight: 500; line-height: 1.3; color: #117B73; margin-bottom: 30px; }
  .stat {
    font-size: 23px; line-height: 1.4; color: #304B47;
    border-left: 5px solid #CF7453; padding-left: 18px;
  }
  .stat b { color: #CF7453; font-weight: 700; }
  svg { display: block; width: 100%; height: auto; }
  .v-all { fill: rgba(17,123,115,0.22); stroke: #117B73; stroke-width: 2; }
  .v-life { fill: rgba(207,116,83,0.55); stroke: #CF7453; stroke-width: 2; }
  .v-axis { stroke: #A9C9B8; stroke-width: 1.5; }
  .v-tick { font: 600 20px Inter, sans-serif; fill: #5d7571; }
  .v-tick-life { fill: #CF7453; }
  .v-note { font: 700 22px Inter, sans-serif; fill: #CF7453; }
  .caption { font-size: 17px; color: #5d7571; margin-top: 8px; padding-left: 10px; }
</style></head><body>
<div class="band"></div>
<div class="card">
  <div>
    <p class="eyebrow">An interactive climate data story</p>
    <h1>Your life in emissions</h1>
    <p class="sub">Who emitted what, and when, across a lifetime</p>
    <p class="stat">Born in ', born, '? <b>', share, '%</b> of all CO&#8322; emitted since 1850 came during your lifetime.</p>
  </div>
  <div>
    ', svg, '
    <p class="caption">World CO&#8322; emissions per year, 1850&ndash;2024</p>
  </div>
</div>
</body></html>')

tmp <- tempfile(fileext = ".html")
writeLines(html, tmp)
webshot2::webshot(
  paste0("file://", tmp), "images/social_card.png",
  vwidth = 1200, vheight = 630, zoom = 2, delay = 1.5
)
