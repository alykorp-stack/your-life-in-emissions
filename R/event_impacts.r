# Build data/events_impact.csv: the world events marked on the scrollytelling events chart and listed in its text.
# One row per event. The two policy milestones (kind = "policy") are kept in the table but not shown on the site.
#
# Run from the project root:  Rscript R/event_impacts.r
# Read by: charts/d_scrollytelling/02_events_impact.r and scrolly/index.qmd

library(tidyverse)

OUT_FILE <- "data/events_impact.csv"

events <- tribble(
  ~event,                         ~start, ~end, ~kind,    ~category,    ~description,
  "World War I",                  1914,   1918, "event",  "geopolitics", "The First World War diverts industry and trade to the war effort and disrupts coal and shipping.",
  "Great Depression",             1929,   1933, "event",  "economy",     "A worldwide slump in industrial output and trade cuts energy demand.",
  "World War II",                 1939,   1945, "event",  "geopolitics", "Total war reshapes industry and energy use across most of the major economies.",
  "1973 oil crisis",              1973,   1975, "event",  "energy",      "OPEC oil embargo sharply raises oil prices and cuts energy demand in many importing countries.",
  "1979 oil crisis",              1979,   1983, "event",  "energy",      "The Iranian Revolution disrupts oil supply and prices roughly double; a deep recession follows.",
  "Fall of the USSR",             1991,   1995, "event",  "geopolitics", "The Soviet Union dissolves; industrial output and emissions in its successor states fall sharply.",
  "Kyoto Protocol",               1997,   1997, "policy", "policy",      "The first international treaty with binding emissions targets for rich countries is adopted.",
  "Asian financial crisis",       1997,   1999, "event",  "economy",     "Currency and banking crises hit East and Southeast Asia and slow industrial growth.",
  "China joins the WTO",          2001,   2007, "event",  "economy",     "China's entry into the World Trade Organization accelerates export-led growth and coal use.",
  "Global financial crisis",      2008,   2010, "event",  "economy",     "A worldwide recession cuts industrial activity; emissions dip in 2009 before rebounding.",
  "Paris Agreement",              2015,   2015, "policy", "policy",      "Nearly every country commits to national climate targets under the Paris Agreement.",
  "COVID-19 pandemic",            2020,   2020, "event",  "health",      "Lockdowns cut transport and industry; global emissions fall sharply for one year.",
  "Energy crisis after Ukraine",  2022,   2023, "event",  "energy",      "Russia's invasion of Ukraine disrupts gas and oil markets and raises energy prices."
)

events |>
  arrange(start, event) |>
  write_csv(OUT_FILE)
