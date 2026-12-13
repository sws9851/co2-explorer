# CO2 Explorer: interactive companion to our STAT 2240 project (Team 4)
library(shiny)
library(bslib)
library(bsicons)
library(plotly)
library(lmtest)

# ---- data and model (same as the Phase 3 report) ----
d <- read.csv("co2_clean.csv")
raw <- read.csv("co2_raw.csv")
d$iso3 <- raw$iso3[match(d$country, raw$country)]
d$lco2 <- log(d$co2)
d$lgdp <- log(d$gdp)

# friendlier country names for display (World Bank names are kept in the data)
nice_names <- c("Egypt, Arab Rep." = "Egypt", "Iran, Islamic Rep." = "Iran", "Korea, Rep." = "South Korea",
                "Russian Federation" = "Russia", "Congo, Dem. Rep." = "DR Congo", "Congo, Rep." = "Republic of the Congo",
                "Gambia, The" = "The Gambia", "Bahamas, The" = "The Bahamas", "Hong Kong SAR, China" = "Hong Kong",
                "Macao SAR, China" = "Macao", "Lao PDR" = "Laos", "Kyrgyz Republic" = "Kyrgyzstan",
                "Slovak Republic" = "Slovakia", "Viet Nam" = "Vietnam", "Syrian Arab Republic" = "Syria",
                "Brunei Darussalam" = "Brunei", "Puerto Rico (US)" = "Puerto Rico", "Turkiye" = "Türkiye",
                "Yemen, Rep." = "Yemen", "Venezuela, RB" = "Venezuela", "Cabo Verde" = "Cape Verde",
                "Micronesia, Fed. Sts." = "Micronesia", "St. Lucia" = "Saint Lucia",
                "St. Vincent and the Grenadines" = "Saint Vincent and the Grenadines",
                "St. Kitts and Nevis" = "Saint Kitts and Nevis", "Cayman Islands" = "Cayman Islands")
d$name <- ifelse(d$country %in% names(nice_names), nice_names[d$country], d$country)

m <- lm(log(co2) ~ log(gdp) + renew + urban + industry, data = d)
n <- nrow(d)
p <- length(coef(m))
X <- model.matrix(m)
XtXi <- solve(t(X) %*% X)
SSE <- sum(resid(m)^2)
SST <- sum((d$lco2 - mean(d$lco2))^2)
MSE <- SSE / (n - p)
tt <- qt(0.975, n - p)
b <- coef(m)

d$fit <- fitted(m)
d$res <- resid(m)
d$pred <- exp(d$fit)
d$gap <- 100 * (d$co2 / d$pred - 1)  # % above (+) or below (-) the model's prediction
d$cook <- cooks.distance(m)
d$lev <- hatvalues(m)
d$rstud <- rstudent(m)

# b'beta with its 95% CI (mean) and PI (one country), as in the manual (Chapter 3)
intervals <- function(gdp, renew, urban, industry) {
  x0 <- c(1, log(gdp), renew, urban, industry)
  f <- sum(x0 * b)
  h <- as.numeric(t(x0) %*% XtXi %*% x0)
  c(fit = f, cl = f - tt * sqrt(MSE * h), cu = f + tt * sqrt(MSE * h),
    pl = f - tt * sqrt(MSE * (1 + h)), pu = f + tt * sqrt(MSE * (1 + h)))
}

# assumption tests (same as the report)
p_reset <- resettest(m, power = 2:3, type = "fitted")$p.value
p_bp <- bptest(m)$p.value
sw <- shapiro.test(resid(m))
dw <- dwtest(m, alternative = "two.sided")

# train-test (same random numbers as the report: seed 123, then 500 more splits)
metrics <- function(a, f) c(RMSE = sqrt(mean((a - f)^2)), MAE = mean(abs(a - f)),
                            R2 = 1 - sum((a - f)^2) / sum((a - mean(a))^2))
split_fit <- function(id) {
  f <- lm(log(co2) ~ log(gdp) + renew + urban + industry, data = d[id, ])
  list(id = id, tr = metrics(d$lco2[id], predict(f, d[id, ])),
       te = metrics(d$lco2[-id], predict(f, d[-id, ])), pred = predict(f, d[-id, ]))
}
set.seed(123)
s123 <- split_fit(sample(1:n, size = round(0.7 * n)))
rep500 <- t(replicate(500, split_fit(sample(1:n, size = round(0.7 * n)))$te))
flag12 <- d$country[d$cook > 4 / n]

navy <- "#1F3864"; ember <- "#D9541E"; green <- "#2E8B57"; blue <- "#2E5597"; grey <- "#8C9AAE"; sky <- "#9DC3E6"
fmt <- function(x, k = 3) formatC(x, format = "f", digits = k, big.mark = ",")
pfmt <- function(x) ifelse(x < 0.001, "< 0.001", fmt(x, 3))
choices <- setNames(d$country, d$name)[order(d$name)]
nm <- function(cty) d$name[d$country == cty]

clean_plot <- function(pp, ...) {
  layout(pp, ..., font = list(family = "Inter, Segoe UI, Arial, sans-serif", color = "#33415C"),
         paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", hoverlabel = list(font = list(size = 13))) |>
    config(displayModeBar = FALSE, scrollZoom = FALSE)
}
big <- function(value, label, color = navy, sub = NULL) {
  div(class = "big-stat",
      div(class = "big-num", style = paste0("color:", color), value),
      div(class = "big-label", label),
      if (!is.null(sub)) div(class = "big-sub", sub))
}
check_title <- function(q, verdict, ok = TRUE) {
  div(class = "d-flex align-items-center gap-3 w-100",
      span(class = if (ok) "check ok" else "check no", if (ok) bs_icon("check-lg") else bs_icon("x-lg")),
      div(div(class = "fw-semibold", q), div(class = "small text-muted", verdict)))
}

css <- "
body { background: #F4F6FA; }
.navbar { background: #ffffff !important; box-shadow: 0 2px 12px rgba(31,56,100,.07); position: sticky; top: 0; z-index: 1030; }
.tab-content > .tab-pane { max-width: 1240px; margin: 0 auto; padding: 8px 20px 10px 20px; }
.navbar-brand { font-weight: 700; color: #1F3864 !important; }
.nav-link { font-weight: 500; }
.card { border: none; border-radius: 18px; box-shadow: 0 6px 24px rgba(31,56,100,.07); }
.card-header { background: transparent; border-bottom: 1px solid #EEF1F6; font-weight: 600; color: #1F3864; padding-top: 14px; }
.hero { background: linear-gradient(120deg, #1F3864 0%, #2E5597 60%, #2E8B57 130%); color: #fff; border-radius: 22px;
        padding: 46px 48px; margin: 6px 0 22px 0; position: relative; overflow: hidden; }
.hero::after { content: ''; position: absolute; right: -80px; top: -80px; width: 320px; height: 320px; border-radius: 50%;
               background: rgba(255,255,255,.07); }
.hero h1 { font-weight: 800; font-size: 2.35rem; line-height: 1.2; max-width: 880px; margin-bottom: 14px; }
.hero p { font-size: 1.12rem; opacity: .92; max-width: 760px; margin-bottom: 22px; }
.hero .btn { border-radius: 999px; padding: 10px 22px; font-weight: 600; }
.finding { height: 100%; padding: 26px 26px 22px 26px; }
.finding .icon { width: 52px; height: 52px; border-radius: 16px; display: flex; align-items: center; justify-content: center;
                 font-size: 1.5rem; color: #fff; margin-bottom: 14px; }
.finding .num { font-size: 2.4rem; font-weight: 800; line-height: 1.05; }
.finding .what { font-weight: 600; color: #1F3864; margin: 6px 0 6px 0; }
.finding .why { color: #5B6475; font-size: .95rem; }
.big-stat { text-align: center; padding: 6px 4px; }
.big-num { font-size: 2.5rem; font-weight: 800; line-height: 1.05; }
.big-label { font-weight: 600; color: #1F3864; margin-top: 4px; }
.big-sub { color: #6B7385; font-size: .88rem; margin-top: 2px; }
.section-title { font-weight: 800; color: #1F3864; font-size: 1.55rem; margin: 26px 0 4px 0; }
.section-sub { color: #5B6475; margin-bottom: 14px; }
.check { width: 38px; height: 38px; border-radius: 50%; display: inline-flex; align-items: center; justify-content: center; flex: none; font-size: 1.2rem; }
.check.ok { background: #E3F2EA; color: #2E8B57; } .check.no { background: #FBE6DE; color: #D9541E; }
.accordion-button { padding: 16px 20px; }
.accordion-item { border: none; border-radius: 14px !important; margin-bottom: 10px; box-shadow: 0 4px 16px rgba(31,56,100,.06); overflow: hidden; }
.pill { display: inline-block; padding: 3px 12px; border-radius: 999px; font-size: .82rem; font-weight: 600; background: #EEF2F8; color: #1F3864; }
.scenario-box { background: #F7F9FC; border-radius: 14px; padding: 14px 16px; }
.irs--shiny .irs-bar { background: #2E5597; border-top: 1px solid #2E5597; border-bottom: 1px solid #2E5597; }
.irs--shiny .irs-single { background: #1F3864; }
.form-label, .control-label { font-weight: 600; color: #33415C; }
@media (max-width: 576px) { .hero { padding: 28px 22px; } .hero h1 { font-size: 1.6rem; } .tab-content > .tab-pane { padding: 6px 8px; } .big-num { font-size: 2rem; } }
.footer-note { color: #7A8294; font-size: .85rem; text-align: center; margin: 26px 0 10px 0; }
"

theme <- bs_theme(version = 5, primary = navy, secondary = grey, success = green, danger = ember,
                  base_font = font_google("Inter", local = FALSE), heading_font = font_google("Inter", local = FALSE),
                  "border-radius" = "12px")

# ---- user interface ----
ui <- page_navbar(
  title = span(bs_icon("globe-americas"), " CO₂ Explorer"),
  id = "nav", theme = theme, fillable = FALSE,
  window_title = "CO2 Explorer | STAT 2240 Team 4",
  header = tags$head(tags$style(HTML(css))),

  # 1. the story
  nav_panel("The story", icon = bs_icon("book"),
    div(class = "hero",
      h1("Why does a person in Qatar emit over 900 times more CO₂ than a person in DR Congo?"),
      p("We studied 180 countries to find out how much of the gap comes from income, and how much from things a country can change, such as its energy mix."),
      actionButton("go_country", span(bs_icon("search"), " Explore a country"), class = "btn-light me-2"),
      actionButton("go_check", span(bs_icon("shield-check"), " Can we trust it?"), class = "btn-outline-light")
    ),
    layout_columns(col_widths = c(4, 4, 4),
      card(div(class = "finding",
        div(class = "icon", style = paste0("background:", ember), bs_icon("cash-coin")),
        div(class = "num", style = paste0("color:", ember), "+0.83%"),
        div(class = "what", "more CO₂ for every 1% more income"),
        div(class = "why", "Richer countries emit more, but emissions grow more slowly than income."))),
      card(div(class = "finding",
        div(class = "icon", style = paste0("background:", green), bs_icon("wind")),
        div(class = "num", style = paste0("color:", green), "−1.42%"),
        div(class = "what", "less CO₂ for every extra point of renewables"),
        div(class = "why", "At the same income, 10 more points of renewable energy means about 14% less CO₂."))),
      card(div(class = "finding",
        div(class = "icon", style = paste0("background:", blue), bs_icon("buildings")),
        div(class = "num", style = paste0("color:", blue), "No effect"),
        div(class = "what", "from cities, once income is known"),
        div(class = "why", "Urban countries emit more only because they are richer. Industry, in contrast, adds about 2% per point.")))
    ),
    div(class = "section-title", "The world map"),
    div(class = "section-sub", "Hover over a country. Switch the map to see where countries emit more or less than our model expects."),
    card(
      card_header(radioButtons("map_var", NULL, inline = TRUE,
                               choices = c("CO₂ per person" = "co2", "More or less than expected" = "gap"))),
      plotlyOutput("map", height = "470px")
    ),
    div(class = "section-title", "How good is the model?"),
    layout_columns(col_widths = c(4, 4, 4),
      card(big("90%", "of the differences explained", navy, "R² = 0.8977 across 180 countries")),
      card(big("89%", "explained in countries it never saw", blue, "test R² = 0.8867 for 54 test countries")),
      card(big("5 / 5", "reliability checks passed", green, "see “Can we trust it?”"))
    ),
    div(class = "footer-note", "STAT 2240 Applied Regression Analysis, Fall 2026 | Instructor: Dr. Yahia Tohamy | Team 4 | Data: World Bank, 2019")
  ),

  # 2. explore a country
  nav_panel("Explore a country", value = "country", icon = bs_icon("search"),
    div(class = "section-title", "Pick a country, then change its numbers"),
    div(class = "section-sub", "See what the model expects for a country, and what would happen if its income or energy mix were different."),
    layout_columns(col_widths = c(5, 7),
      card(
        selectInput("country", "Country", choices = choices, selected = "Egypt, Arab Rep.", width = "100%"),
        uiOutput("profile")
      ),
      card(
        card_header(span(bs_icon("sliders"), " What if...?")),
        layout_columns(col_widths = c(6, 6),
          sliderInput("s_gdp", "Income per person ($)", min = 1000, max = 135000, value = 15027, step = 1, pre = "$", width = "100%", ticks = FALSE),
          sliderInput("s_renew", "Renewable energy (%)", min = 0, max = 100, value = 6.2, step = 0.1, width = "100%", ticks = FALSE),
          sliderInput("s_urban", "People in cities (%)", min = 10, max = 100, value = 42.5, step = 0.1, width = "100%", ticks = FALSE),
          sliderInput("s_industry", "Industry share of the economy (%)", min = 4, max = 63, value = 35.8, step = 0.1, width = "100%", ticks = FALSE)
        ),
        uiOutput("scenario"),
        div(class = "mt-2", actionButton("reset", span(bs_icon("arrow-counterclockwise"), " Back to the real values"), class = "btn-outline-primary btn-sm"))
      )
    ),
    card(card_header("Every country: real CO₂ against what the model expects"),
         plotlyOutput("ap_plot", height = "430px"),
         card_footer(class = "small text-muted", "Points on the dashed line are predicted perfectly. Above the line: the country emits more than expected.")),
    accordion(open = FALSE,
      accordion_panel("How are these numbers calculated?", icon = bs_icon("calculator"),
        withMathJax(p("We use the model ", "\\(\\ln(co2) = -7.3766 + 0.8295\\ln(gdp) - 0.0142\\,renew + 0.0019\\,urban + 0.0197\\,industry\\)",
          ". For a country with values \\(b = (1, \\ln(gdp), renew, urban, industry)'\\), the prediction is \\(b'\\hat\\beta\\). ",
          "The 95% range for one country is \\(b'\\hat\\beta \\pm t_{(175,\\,0.025)}\\sqrt{\\hat\\sigma^2(1 + b'(X'X)^{-1}b)}\\) (Tohamy, 2026, Chapter 3), ",
          "converted back to tonnes with \\(e^x\\). The results describe patterns in 2019 data; they do not prove what a policy would cause."))))
  ),

  # 3. can we trust it?
  nav_panel("Can we trust it?", value = "check", icon = bs_icon("shield-check"),
    div(class = "section-title", "Does it predict countries it has never seen?"),
    div(class = "section-sub", "We built the model on 70% of the countries and tested it on the other 30%. A model that only memorizes would fail this test."),
    card(
      layout_columns(col_widths = c(7, 5),
        plotlyOutput("tt_plot", height = "320px"),
        div(
          layout_columns(col_widths = c(6, 6),
            big(paste0(fmt(100 * s123$tr["R2"], 1), "%"), "explained, own 126", navy, "training countries"),
            big(paste0(fmt(100 * s123$te["R2"], 1), "%"), "explained, unseen 54", blue, "test countries")),
          actionButton("newsplit", span(bs_icon("shuffle"), " Try another random split"), class = "btn-primary btn-sm my-2"),
          uiOutput("split_note"),
          plotlyOutput("rep_plot", height = "160px")
        ))),
    div(class = "section-title", "Five checks, five passes"),
    div(class = "section-sub", "A regression is only trustworthy if some conditions hold (assumptions MLR 5 to 8 in the course manual, plus a check for unusual countries). Open each check to see the evidence."),
    accordion(id = "checks", open = FALSE, multiple = FALSE,
      accordion_panel(value = "c1", check_title("1. Are the errors just random noise?",
          sprintf("Yes. No pattern is left in the errors (RESET test, p = %s).", fmt(p_reset, 3))),
        layout_columns(col_widths = c(7, 5),
          plotlyOutput("rf_plot", height = "300px"),
          div(p("Each dot is a country: how far its real CO₂ is from the prediction (the error). If the model's shape were wrong, the dots would curve or slope. They scatter evenly around zero."),
              p(class = "small text-muted", "Test: Ramsey's RESET adds squared and cubed predictions to the model; they do not help (F = 2.73, below the critical 3.048). Assumption MLR 5 (no endogeneity). Factors we could not measure, such as climate, can still matter, so the results are associations, not causes.")))),
      accordion_panel(value = "c2", check_title("2. Is the model equally accurate for all countries?",
          sprintf("Yes. The size of the errors does not depend on the country's values (Breusch-Pagan, p = %s).", fmt(p_bp, 3))),
        p("If the errors were much bigger for, say, rich countries, our confidence intervals would be wrong. The Breusch-Pagan test checks whether income, renewables, cities or industry can explain the size of the errors: they cannot (BP = 2.56, below the critical 9.488). Assumption MLR 6 (constant variance). In the plot of check 1, the spread of the dots is about the same everywhere.")),
      accordion_panel(value = "c3", check_title("3. Do the errors follow a bell curve?",
          sprintf("Yes (Shapiro-Wilk, p = %s). This makes our tests and intervals valid.", fmt(sw$p.value, 3))),
        layout_columns(col_widths = c(6, 6),
          plotlyOutput("hist_plot", height = "280px"),
          p("Our tests and confidence intervals assume the errors follow a normal (bell-shaped) distribution. The histogram has that shape, and the Shapiro-Wilk test finds no evidence against it (W = 0.9948). Assumption MLR 7."))),
      accordion_panel(value = "c4", check_title("4. Are the errors independent of each other?",
          sprintf("Yes (Durbin-Watson = %s, p = %s).", fmt(dw$statistic, 2), fmt(dw$p.value, 3))),
        p("If one country's error helped predict the next one's, our standard errors would be too small. A Durbin-Watson value near 2 means no such link. Our countries are in alphabetical order, so this mainly shows that the order of the data does not matter. Assumption MLR 8.")),
      accordion_panel(value = "c5", check_title("5. Does any single country drive the results?",
          sprintf("No. The most influential country (Macao) has Cook's distance %s, far below the danger level of 1.", fmt(max(d$cook), 2))),
        layout_columns(col_widths = c(5, 7),
          div(
            p("Remove any countries and the model is fitted again instantly. The conclusions do not change, even without the 12 most unusual countries."),
            selectizeInput("drop", "Countries to remove", choices = choices, multiple = TRUE, width = "100%",
                           options = list(placeholder = "Type a country...")),
            actionButton("drop12", "Remove the 12 most unusual", class = "btn-outline-primary btn-sm me-1"),
            actionButton("drop0", "Keep all", class = "btn-outline-secondary btn-sm")
          ),
          uiOutput("refit_cards")))
    ),
    div(class = "section-title", "For statisticians"),
    accordion(open = FALSE,
      accordion_panel("Full model output: coefficients, tests and 95% confidence intervals", icon = bs_icon("table"),
        tableOutput("coef_tab"),
        p(class = "small text-muted", "H₀: β = 0 for each coefficient; reject if |Tc| > t(175, 0.025) = 1.974. R² = 0.8977, adjusted R² = 0.8954.")),
      accordion_panel("ANOVA table and F-test", icon = bs_icon("grid-3x3"),
        tableOutput("anova_tab"),
        p(class = "small text-muted", "H₀: all four slopes are 0. Fc = 383.9 > Ft = F(4, 175, 0.05) = 2.423, so the model is significant.")))
  ),

  # 4. about
  nav_panel("About", icon = bs_icon("info-circle"),
    div(class = "section-title", "About this project"),
    layout_columns(col_widths = c(8, 4),
      card(
        p("This app is an interactive companion to the final report of ", strong("Team 4"), " in STAT 2240: Applied Regression Analysis (Fall 2026), taught by Dr. Yahia Tohamy."),
        p(strong("Data. "), "World Bank World Development Indicators for 2019: CO₂ emissions per person (from the EU's EDGAR database), GDP per person adjusted for prices, the renewable share of energy, the urban population share, and the industry share of GDP. After cleaning, 180 countries remain."),
        p(strong("Model. "), "ln(co2) = β₀ + β₁ ln(gdp) + β₂ renew + β₃ urban + β₄ industry + ε, fitted by ordinary least squares, following the course manual (Tohamy, 2026). Every number in this app matches the report."),
        p(strong("Caution. "), "The model shows patterns across countries in one year. It does not prove that changing one factor would cause emissions to change.")
      ),
      card(
        h5("Team 4", class = "fw-bold"),
        p("Samir Mohamed", br(), "Omar Mohamed", br(), "Sama AboElgheet", br(), "Shahd Talal"),
        p(class = "small text-muted", "Built in R with Shiny, bslib and plotly.")
      )
    )
  )
)

# ---- server ----
server <- function(input, output, session) {
  observeEvent(input$go_country, nav_select("nav", "country"))
  observeEvent(input$go_check, nav_select("nav", "check"))

  # map
  output$map <- renderPlotly({
    if (input$map_var == "co2") {
      z <- log10(d$co2)
      cs <- list(list(0, "#FFF7EC"), list(0.3, "#FDD49E"), list(0.55, "#FC8D59"), list(0.8, "#D7301F"), list(1, "#7F0000"))
      cb <- list(title = "tonnes<br>per person", tickvals = log10(c(0.1, 0.3, 1, 3, 10, 30)), ticktext = c("0.1", "0.3", "1", "3", "10", "30"))
      zr <- c(log10(0.04), log10(45))
    } else {
      z <- pmax(pmin(d$gap, 150), -75)
      cs <- list(list(0, green), list(1/3, "#F7F7F7"), list(1, ember))
      cb <- list(title = "vs. expected", tickvals = c(-75, -50, 0, 50, 100, 150),
                 ticktext = c("−75%", "−50%", "as expected", "+50%", "+100%", "+150%"))
      zr <- c(-75, 150)
    }
    txt <- sprintf("<b>%s</b><br>Real: %s t per person<br>Expected by the model: %s t<br>%s",
                   d$name, fmt(d$co2, 2), fmt(d$pred, 2),
                   ifelse(d$gap >= 0, paste0(fmt(d$gap, 0), "% more than expected"), paste0(fmt(-d$gap, 0), "% less than expected")))
    plot_ly(d, type = "choropleth", locations = ~iso3, z = z, text = txt, hoverinfo = "text",
            colorscale = cs, zmin = zr[1], zmax = zr[2], colorbar = c(cb, list(len = 0.75, thickness = 14)),
            marker = list(line = list(color = "white", width = 0.5))) |>
      clean_plot(geo = list(showframe = FALSE, showcoastlines = FALSE, projection = list(type = "natural earth"),
                            showcountries = TRUE, countrycolor = "white", landcolor = "#E3E7EE", showland = TRUE,
                            lataxis = list(range = c(-58, 85))),
                 margin = list(l = 0, r = 0, t = 0, b = 0))
  })

  # country page
  start_vals <- function(r) c(gdp = round(r$gdp), renew = round(r$renew, 1), urban = round(r$urban, 1), industry = round(r$industry, 1))
  set_sliders <- function() {
    v <- start_vals(d[d$country == input$country, ])
    updateSliderInput(session, "s_gdp", value = v[["gdp"]])
    updateSliderInput(session, "s_renew", value = v[["renew"]])
    updateSliderInput(session, "s_urban", value = v[["urban"]])
    updateSliderInput(session, "s_industry", value = v[["industry"]])
  }
  observeEvent(input$country, set_sliders())
  observeEvent(input$reset, set_sliders())

  sim <- reactive({
    r <- d[d$country == input$country, ]
    v <- start_vals(r)
    pick <- function(inp, k) if (isTRUE(all.equal(inp, v[[k]]))) r[[k]] else inp  # unchanged slider = exact value
    x <- c(gdp = pick(input$s_gdp, "gdp"), renew = pick(input$s_renew, "renew"),
           urban = pick(input$s_urban, "urban"), industry = pick(input$s_industry, "industry"))
    list(r = r, x = x, base = intervals(r$gdp, r$renew, r$urban, r$industry),
         new = intervals(x[["gdp"]], x[["renew"]], x[["urban"]], x[["industry"]]))
  })

  output$profile <- renderUI({
    r <- d[d$country == input$country, ]
    iv <- intervals(r$gdp, r$renew, r$urban, r$industry)
    med <- sapply(d[, c("gdp", "renew", "urban", "industry")], median)
    rank <- sum(d$co2 > r$co2) + 1
    tagList(
      layout_columns(col_widths = c(6, 6),
        big(fmt(r$co2, 2), "tonnes per person (real)", ember, paste0("rank ", rank, " of 180")),
        big(fmt(exp(iv["fit"]), 2), "expected by the model", blue,
            paste0("likely range ", fmt(exp(iv["pl"]), 1), " to ", fmt(exp(iv["pu"]), 1)))),
      div(class = "text-center my-2",
        span(class = "pill", style = paste0("color:", if (r$gap >= 0) ember else green),
             if (r$gap >= 0) paste0(fmt(r$gap, 0), "% more than expected") else paste0(fmt(-r$gap, 0), "% less than expected"))),
      tags$table(class = "table table-sm mt-3 mb-0",
        tags$thead(tags$tr(tags$th(""), tags$th(r$name), tags$th("Typical country"))),
        tags$tbody(
          tags$tr(tags$td("Income per person"), tags$td(paste0("$", fmt(r$gdp, 0))), tags$td(paste0("$", fmt(med["gdp"], 0)))),
          tags$tr(tags$td("Renewable energy"), tags$td(paste0(fmt(r$renew, 1), "%")), tags$td(paste0(fmt(med["renew"], 1), "%"))),
          tags$tr(tags$td("People in cities"), tags$td(paste0(fmt(r$urban, 1), "%")), tags$td(paste0(fmt(med["urban"], 1), "%"))),
          tags$tr(tags$td("Industry"), tags$td(paste0(fmt(r$industry, 1), "%")), tags$td(paste0(fmt(med["industry"], 1), "%")))))
    )
  })

  output$scenario <- renderUI({
    s <- sim()
    ch <- 100 * (exp(s$new["fit"] - s$base["fit"]) - 1)
    parts <- 100 * (exp(c(Income = b[[2]] * (log(s$x[["gdp"]]) - log(s$r$gdp)),
                          Renewables = b[[3]] * (s$x[["renew"]] - s$r$renew),
                          Cities = b[[4]] * (s$x[["urban"]] - s$r$urban),
                          Industry = b[[5]] * (s$x[["industry"]] - s$r$industry))) - 1)
    parts <- parts[abs(parts) >= 0.05]
    out <- input$s_gdp < min(d$gdp) || input$s_industry > max(d$industry)
    col <- if (abs(ch) < 0.05) navy else if (ch < 0) green else ember
    div(class = "scenario-box mt-1",
      layout_columns(col_widths = c(6, 6),
        big(paste0(fmt(exp(s$new["fit"]), 2), " t"), "expected in your scenario", col,
            paste0("likely range ", fmt(exp(s$new["pl"]), 1), " to ", fmt(exp(s$new["pu"]), 1), " t")),
        big(if (abs(ch) < 0.05) "0%" else sprintf("%+.1f%%", ch), "change from the real values", col,
            if (length(parts)) paste(paste0(names(parts), " ", sprintf("%+.1f%%", parts)), collapse = " | ") else "Move a slider to start")),
      if (out) p(class = "small text-danger text-center mb-0", "Some values are outside the range of our data, so treat this with care.")
    )
  })

  output$ap_plot <- renderPlotly({
    sel <- d$country == input$country
    lt <- c(0.05, 0.1, 0.3, 1, 3, 10, 30)
    plot_ly() |>
      add_trace(data = d[!sel, ], x = ~pred, y = ~co2, type = "scatter", mode = "markers", name = "Other countries",
                marker = list(color = sky, size = 9, line = list(color = "white", width = 1)), text = ~name,
                hovertemplate = "<b>%{text}</b><br>Expected %{x:.2f} t<br>Real %{y:.2f} t<extra></extra>") |>
      add_trace(x = c(0.03, 60), y = c(0.03, 60), type = "scatter", mode = "lines", name = "Perfect prediction",
                line = list(color = grey, dash = "dash"), hoverinfo = "skip") |>
      add_trace(data = d[sel, ], x = ~pred, y = ~co2, type = "scatter", mode = "markers+text", name = nm(input$country),
                marker = list(color = ember, size = 16, line = list(color = "white", width = 2)),
                text = ~name, textposition = "top center", textfont = list(size = 14, color = ember), hoverinfo = "skip") |>
      clean_plot(xaxis = list(type = "log", title = "Expected by the model (t per person)", tickvals = lt, ticktext = lt, gridcolor = "#EEF1F6"),
                 yaxis = list(type = "log", title = "Real (t per person)", tickvals = lt, ticktext = lt, gridcolor = "#EEF1F6"),
                 showlegend = FALSE, margin = list(t = 10))
  })

  # trust page
  split_now <- reactiveVal(s123)
  observeEvent(input$newsplit, split_now(split_fit(sample(1:n, size = round(0.7 * n)))))
  output$tt_plot <- renderPlotly({
    s <- split_now()
    te <- d[-s$id, ]
    lt <- c(0.05, 0.1, 0.3, 1, 3, 10, 30)
    plot_ly(x = exp(s$pred), y = te$co2, text = te$name, type = "scatter", mode = "markers",
            marker = list(color = blue, size = 9, opacity = 0.8, line = list(color = "white", width = 1)),
            hovertemplate = "<b>%{text}</b><br>Predicted %{x:.2f} t<br>Real %{y:.2f} t<extra></extra>") |>
      add_lines(x = c(0.03, 60), y = c(0.03, 60), line = list(color = grey, dash = "dash"), inherit = FALSE, hoverinfo = "skip") |>
      clean_plot(xaxis = list(type = "log", title = "Predicted for test countries (t)", gridcolor = "#EEF1F6", tickvals = lt, ticktext = lt),
                 yaxis = list(type = "log", title = "Real (t)", gridcolor = "#EEF1F6", tickvals = lt, ticktext = lt), showlegend = FALSE, margin = list(t = 10))
  })
  output$split_note <- renderUI({
    s <- split_now()
    p(class = "small", strong(sprintf("This split: test R² = %s", fmt(s$te["R2"], 3))),
      sprintf(" (training %s). Test error is %+.1f%% compared with training.", fmt(s$tr["R2"], 3), 100 * (s$te["RMSE"] / s$tr["RMSE"] - 1)))
  })
  output$rep_plot <- renderPlotly({
    r2 <- split_now()$te["R2"]
    plot_ly(x = rep500[, "R2"], type = "histogram", nbinsx = 35, marker = list(color = sky, line = list(color = "white", width = 1)),
            hovertemplate = "Test R² %{x}<br>%{y} splits<extra></extra>") |>
      clean_plot(xaxis = list(title = "Test R² in 500 random splits"), yaxis = list(title = "", showticklabels = FALSE),
                 margin = list(t = 0, b = 40),
                 shapes = list(list(type = "line", x0 = r2, x1 = r2, y0 = 0, y1 = 1, yref = "paper", line = list(color = ember, width = 3))))
  })

  observeEvent(input$drop12, updateSelectizeInput(session, "drop", selected = flag12))
  observeEvent(input$drop0, updateSelectizeInput(session, "drop", selected = character(0)))
  output$refit_cards <- renderUI({
    keep <- !(d$country %in% input$drop)
    f <- lm(log(co2) ~ log(gdp) + renew + urban + industry, data = d[keep, ])
    a <- coef(summary(m)); z <- coef(summary(f))
    row <- function(i, label, unit, k) {
      same <- sign(a[i, 1]) == sign(z[i, 1]) && (a[i, 4] < 0.05) == (z[i, 4] < 0.05)
      tags$tr(tags$td(label),
              tags$td(sprintf("%+.2f%% %s", k * a[i, 1], unit), if (a[i, 4] >= 0.05) span(class = "text-muted small", " (not significant)")),
              tags$td(sprintf("%+.2f%% %s", k * z[i, 1], unit), if (z[i, 4] >= 0.05) span(class = "text-muted small", " (not significant)")),
              tags$td(if (same) span(class = "check ok", style = "width:28px;height:28px;font-size:.9rem", bs_icon("check-lg"))
                      else span(class = "check no", style = "width:28px;height:28px;font-size:.9rem", bs_icon("x-lg"))))
    }
    tagList(
      p(class = "small text-muted mb-1", sprintf("%d removed: %d countries, R² = %s", sum(!keep), sum(keep), fmt(summary(f)$r.squared, 4))),
      tags$table(class = "table table-sm align-middle",
        tags$thead(tags$tr(tags$th("Effect on CO₂"), tags$th("All 180"), tags$th("After removing"), tags$th("Same conclusion?"))),
        tags$tbody(row(2, "Income", "per 1%", 1), row(3, "Renewables", "per point", 100),
                   row(4, "Cities", "per point", 100), row(5, "Industry", "per point", 100))))
  })

  output$rf_plot <- renderPlotly({
    lo <- lowess(d$fit, d$res)
    plot_ly(d, x = ~fit, y = ~res, text = ~name, type = "scatter", mode = "markers",
            marker = list(color = blue, size = 8, opacity = 0.7, line = list(color = "white", width = 1)),
            hovertemplate = "<b>%{text}</b><br>error %{y:.2f}<extra></extra>") |>
      add_lines(x = lo$x, y = lo$y, line = list(color = ember, width = 3), inherit = FALSE, hoverinfo = "skip") |>
      clean_plot(xaxis = list(title = "Prediction, ln(co2)", zeroline = FALSE, gridcolor = "#EEF1F6"),
                 yaxis = list(title = "Error", zerolinecolor = grey, gridcolor = "#EEF1F6"), showlegend = FALSE, margin = list(t = 10))
  })
  output$hist_plot <- renderPlotly({
    xs <- seq(-1.6, 1.6, length.out = 200)
    plot_ly(x = d$res, type = "histogram", histnorm = "probability density", nbinsx = 22, name = "Errors",
            marker = list(color = sky, line = list(color = "white", width = 1)), hoverinfo = "skip") |>
      add_lines(x = xs, y = dnorm(xs, 0, sqrt(MSE)), line = list(color = navy, width = 3), name = "Bell curve", inherit = FALSE) |>
      clean_plot(xaxis = list(title = "Error (ln scale)"), yaxis = list(title = "", showticklabels = FALSE),
                 showlegend = FALSE, bargap = 0.05, margin = list(t = 10))
  })

  output$coef_tab <- renderTable({
    cs <- coef(summary(m)); ci <- confint(m)
    data.frame(Term = c("Intercept", "ln(gdp)", "renew", "urban", "industry"),
               `β̂` = fmt(cs[, 1], 6), SE = fmt(cs[, 2], 6), Tc = fmt(cs[, 3], 2), `p-value` = pfmt(cs[, 4]),
               `95% CI` = paste0("(", fmt(ci[, 1], 6), ", ", fmt(ci[, 2], 6), ")"), check.names = FALSE)
  }, striped = TRUE, align = "lrrrrr")
  output$anova_tab <- renderTable(data.frame(
    Source = c("Model", "Residual", "Total"), df = c("4", "175", "179"),
    SS = fmt(c(SST - SSE, SSE, SST), 5), MS = c(fmt((SST - SSE) / 4, 5), fmt(MSE, 5), ""),
    F = c(fmt(((SST - SSE) / 4) / MSE, 1), "", "")), striped = TRUE)
}

shinyApp(ui, server)
