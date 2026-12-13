# CO₂ Explorer

An interactive website for our STAT 2240 (Applied Regression Analysis, Fall 2026) project, *What Drives a Country's CO₂ Emissions per Person? A Multiple Regression Study of Income, Energy, and Economic Structure in 180 Countries*.

**Live site:** https://co2emissions.shinyapps.io/co2-explorer/

Instructor: Dr. Yahia Tohamy | Team 4: Samir Mohamed, Omar Mohamed, Sama AboElgheet, Shahd Talal

## What the site does

The site turns our final report into something anyone can explore. It has four pages:

1. **The story:** our three findings in plain words, and a world map of CO₂ per person or of how much more or less each country emits than our model expects.
2. **Explore a country:** pick any of the 180 countries, compare its real and expected CO₂, and move sliders for income, renewables, urbanization and industry to see what the model expects, with a 95% prediction interval.
3. **Can we trust it?:** the 70/30 train-test result (with a button for a new random split and the 500 repeated splits), the five diagnostic checks (RESET, Breusch-Pagan, Shapiro-Wilk, Durbin-Watson, influential points), and a section where you remove countries and the model is refitted live. The full coefficient and ANOVA tables are under "For statisticians".
4. **About:** data source, model and team.

Every number is computed live in R from the same data and the same model as our report, so it matches the report exactly.

## Model

ln(co2) = β₀ + β₁ ln(gdp) + β₂ renew + β₃ urban + β₄ industry + ε, fitted by ordinary least squares on 180 countries (R² = 0.8977).

## Data

World Bank, World Development Indicators, 2019:

| Variable | Meaning | WDI code |
|---|---|---|
| co2 | CO₂ emissions per person (tonnes, excluding land use) | EN.GHG.CO2.PC.CE.AR5 |
| gdp | GDP per person, PPP (constant 2021 international $) | NY.GDP.PCAP.PP.KD |
| renew | Renewable share of final energy use (%) | EG.FEC.RNEW.ZS |
| urban | Urban population share (%) | SP.URB.TOTL.IN.ZS |
| industry | Industry value added (% of GDP) | NV.IND.TOTL.ZS |

- `co2_raw.csv`: 217 countries as downloaded, with ISO3 codes (used for the map) and the Global Carbon Project values used in our consistency check.
- `co2_clean.csv`: the 180 countries used in the analysis.

## Run it locally

```r
install.packages(c("shiny", "bslib", "bsicons", "plotly", "lmtest"))
shiny::runApp("path/to/co2-explorer")
```

## Files

- `app.R`: the whole app (data, model, page layout and server logic)
- `co2_clean.csv`, `co2_raw.csv`: data
