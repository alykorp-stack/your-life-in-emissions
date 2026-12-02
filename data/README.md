# Data

`emissions_country_year.csv` is the master table behind the site. It is built by
`R/emissions_country_year.r` from the files in `raw/` (run from the project root:
`Rscript R/emissions_country_year.r`).

## Folder layout

```
data/
  emissions_country_year.csv      <- master table: one row per country and year, 1850-2024
  emissions_global_year.csv       <- derived tables for the site (see below)
  top_emitter_by_year.csv
  country_groups.csv
  generations.csv
  events.csv
  events_impact.csv
  events_baseline_year.csv
  gases.csv
  raw/
    primap/                       PRIMAP-hist v2.2 (1850-2018), the historical backbone
    owid_co2/                     Annual CO2 by country, 2018-2024 (OWID / Global Carbon Budget)
    worldbank_ch4/                Annual CH4 by country, 1960-2024 (World Bank / EDGAR)
    edgar/                        EDGAR 2025 workbook (fills CH4 gaps) and the JRC report PDF
    owid_population/              Population, to 2023 (OWID)
    worldbank_population/         Population, to 2024 (World Bank), extends OWID past 2023
    gdp/                          GDP in current US$, 1960-2025 (World Bank)
                                  plus GDP in constant 2015 US$ (NY.GDP.MKTP.KD, World Bank), used by the "Emissions per GDP" measure
                                  in charts/d_scrollytelling/03_countries_lifetime.r (not part of the master table)
```

## Derived tables

Each one has its own script in `R/`. Run `R/emissions_country_year.r` first for the ones that read the master table.

| File | Contents | Built from |
|---|---|---|
| `emissions_global_year.csv` | `year, co2_mt, ch4_mtco2e, co2_cum, ch4_cum`: world totals (sum of the countries in the master table) | master table |
| `top_emitter_by_year.csv` | `year, gas, iso_code, country, share`: the largest annual emitter per gas and its share of the world total | master table |
| `country_groups.csv` | `iso_code, country, region, income_group, is_aggregate`: use to keep aggregates (World, EU, income groups) out of country lists | World Bank metadata, plus a few territories and PRIMAP groupings added by hand |
| `generations.csv` | `generation, start_birth_year, end_birth_year`: Silent to Gen Alpha (Pew definitions; Gen Alpha ends at 2024, the last data year) | typed in |
| `events.csv` | `year, label, description, category`: annotations for the charts | typed in |
| `events_impact.csv` | `event, start, end, kind, category, gas, baseline_mt, actual_mt, pct_vs_trend, trend_growth_pct, fit_years, description`: world events (and policy milestones) and how global emissions moved against the trend of the 10 years before each one. `pct_vs_trend` is not a causal effect | `R/event_impacts.r`, global table |
| `events_baseline_year.csv` | `event, gas, year, baseline_mt`: the projected trend for each event window, for drawing the dashed lines | `R/event_impacts.r` |
| `gases.csv` | `gas, gwp20, gwp100, lifetime_years, source`: warming of 1 tonne relative to 1 tonne of CO2 over 20 and 100 years, and time in the air. CO2 has no single lifetime (left empty). The GWP100 of 27.9 is the value used to convert CH4 everywhere else | typed in, IPCC AR6 WG1 Table 7.SM.7 |

## Columns in `emissions_country_year.csv`

| Column | Meaning | Unit |
|---|---|---|
| `iso_code`, `country`, `year` | Key (ISO3 code, name, year) | |
| `co2_mt`, `ch4_mtco2e` | Annual emissions, excluding land use. CH4 converted at GWP100 = 27.9 (IPCC AR6) | Mt CO2e |
| `co2_cum`, `ch4_cum` | Cumulative since 1850 | Mt CO2e |
| `population` | Total population | people |
| `gdp` | Total GDP in current US$ (World Bank, `NY.GDP.MKTP.CD`). Not adjusted for inflation, so values from different decades are not comparable in real terms | $ |
| `co2_per_capita`, `ch4_per_capita` | Emissions per person | t per person |
| `co2_per_gdp`, `ch4_per_gdp` | Emissions per unit of GDP (current US$) | kg per $ |
| `co2_share_annual`, `ch4_share_annual` | Country share of the world total that year | 0 to 1 |
| `co2_share_cum`, `ch4_share_cum` | Country share of the world cumulative total | 0 to 1 |
| `*_rank_annual`, `*_rank_cum`, `*_rank_per_capita` | Rank within the year (1 = highest), per gas | |

World totals are the sum of the countries in the table.

## How 2019-2024 is built

PRIMAP ends in 2018. For later years, each country's 2018 PRIMAP value is scaled by the
newer source's change since 2018 (a growth-rate splice). This keeps PRIMAP's level, so there
is no jump at 2018, and it also means the newer sources' absolute levels are not used.
Population after 2023 works the same way (OWID 2023 x World Bank change).

## Known gaps and approximations

- **Excluded entirely:** Antarctica, Monaco, San Marino, Tokelau, Vatican (no CO2 after 2018);
  Netherlands Antilles (dissolved 2010); Niue (no CH4 or 2024 population in the newer sources).
  Territories that PRIMAP does not list are also absent, e.g. Greenland, Bermuda, Kosovo, Palestine,
  New Caledonia (`EXCLUDE_ISO` in the script covers the ones PRIMAP does list).
- **CH4 from EDGAR:** Taiwan, Anguilla, Cook Islands, St Helena (not in the World Bank file).
- **CH4 proxy:** Serbia, Montenegro, Andorra, Liechtenstein and South Sudan only exist inside
  combined entities in the newer sources; each uses its parent's growth (`CH4_PROXY` in the script).
- **Population:** missing before 1950 for Ireland, Aruba, Anguilla, Cook Islands, Macao,
  St Helena, Turks and Caicos, British Virgin Islands. Missing in 2024 for Anguilla, Cook
  Islands, St Helena, Taiwan.
- **GDP:** current US$ from the World Bank, 1960 onward, but many countries start later. None at all for
  Anguilla, Cook Islands, North Korea, St Helena, Taiwan and the British Virgin Islands. Missing in 2024 for
  those plus Cuba, Eritrea, South Sudan, Syria and Yemen. `gdp`, `*_per_gdp` are empty there. Current US$
  is not adjusted for inflation or price differences, so compare `*_per_gdp` across countries within a
  year, not across decades.
- **Borders:** PRIMAP assigns history to present-day borders (e.g. the USSR is split among
  its successor states).
- **Small states:** per-capita ranks include very small populations (e.g. Palau), which can
  rank high.
- **Sources differ by country.** Levels from the newer sources can differ from PRIMAP by 10%
  or more for some countries (especially methane), which is why they are only used for growth.

## Sources

- PRIMAP-hist v2.2 (Gütschow et al.), `HISTCR` scenario, category `IPCM0EL` (national total excluding land use)
- Our World in Data: annual CO2 (Global Carbon Budget), population (HYDE, Gapminder, UN WPP)
- World Bank WDI: `EN.GHG.CH4.MT.CE.AR5` (CH4 excluding LULUCF, from EDGAR), `SP.POP.TOTL` (population) and `NY.GDP.MKTP.CD` (GDP, current US$)
- EDGAR_2025_GHG, JRC/IEA "GHG emissions of all world countries, 2025 Report"
