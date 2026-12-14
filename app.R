#-------------------------------------------------------------
# Program:    app.Rinstall.packages("rsconnect")
rsconnect::writeManifest("C:/Users/AA843241/OneDrive - University at Albany - SUNY/Desktop/EPI503")
# Project:    TB Trends Dashboard: Kazakhstan, Central Asia, USA
# Data:       WHO Global TB Programme, TB burden estimates
# Programmer: Aigerim Azamatova
# Notes:      Data are downloaded from WHO on first run and saved
#             as TB_burden_countries.csv next to this file.
#-------------------------------------------------------------

library(shiny)
library(ggplot2)
library(dplyr)
library(plotly)

### Data ###
data_file <- "TB_burden_countries.csv"
who_url   <- "https://extranet.who.int/tme/generateCSV.asp?ds=estimates"

if (!file.exists(data_file)) {
  ok <- try(download.file(who_url, data_file, mode = "wb", quiet = TRUE), silent = TRUE)
  if (inherits(ok, "try-error") || !file.exists(data_file)) {
    stop("Could not download WHO data. Download the TB burden estimates CSV from ",
         "https://www.who.int/teams/global-tuberculosis-programme/data ",
         "and save it here as TB_burden_countries.csv")
  }
}

tb_raw <- read.csv(data_file, stringsAsFactors = FALSE)

### Notifications: ART among notified HIV-positive TB patients ###
notif_file <- "TB_notifications.csv"
notif_url  <- "https://extranet.who.int/tme/generateCSV.asp?ds=notifications"
if (!file.exists(notif_file)) {
  try(download.file(notif_url, notif_file, mode = "wb", quiet = TRUE), silent = TRUE)
}

getcol <- function(df, col) if (col %in% names(df)) df[[col]] else rep(NA_real_, nrow(df))

if (file.exists(notif_file)) {
  nt <- read.csv(notif_file, stringsAsFactors = FALSE)
  # newrel_* columns from 2015 on; hiv_art / hivtest_pos before 2015
  art_new <- getcol(nt, "newrel_art") / getcol(nt, "newrel_hivpos")
  art_old <- getcol(nt, "hiv_art")    / getcol(nt, "hivtest_pos")
  notif <- data.frame(iso3 = nt$iso3, year = nt$year,
                      art = pmin(100, 100 * ifelse(is.na(art_new), art_old, art_new)))
  notif$art[!is.finite(notif$art)] <- NA
} else {
  notif <- data.frame(iso3 = character(), year = integer(), art = numeric())
}

# mortality column name differs between WHO releases
mort_col <- intersect(c("e_mort_100k", "e_mort_exc_tbhiv_100k"), names(tb_raw))[1]

tb <- tb_raw %>%
  transmute(country, iso3, year,
            inc    = e_inc_100k,
            inc_lo = e_inc_100k_lo,
            inc_hi = e_inc_100k_hi,
            mort   = if (!is.na(mort_col)) .data[[mort_col]] else NA_real_,
            tbhiv  = if ("e_tbhiv_prct" %in% names(tb_raw)) e_tbhiv_prct else NA_real_)

focus <- c(KAZ = "Kazakhstan", KGZ = "Kyrgyzstan", UZB = "Uzbekistan",
           TJK = "Tajikistan", TKM = "Turkmenistan", RUS = "Russian Federation",
           USA = "United States of America")
tb <- tb %>% filter(iso3 %in% names(focus)) %>%
  mutate(country = unname(focus[iso3])) %>%
  left_join(notif, by = c("iso3", "year"))

yr_min <- min(tb$year); yr_max <- max(tb$year)

### Map data ###
# USA: CDC Reported Tuberculosis in the United States, 2024 (reporting areas)
us <- read.csv("us_tb_states.csv", stringsAsFactors = FALSE)
# New York State + New York City combined; population back-calculated from cases / rate
ny <- us %>% filter(abbr %in% c("NY_rest", "NYC"))
ny_comb <- data.frame(
  area = "New York (incl. NYC)", abbr = "NY",
  cases_2023 = sum(ny$cases_2023), cases_2024 = sum(ny$cases_2024),
  rate_2023 = sum(ny$cases_2023) / sum(ny$cases_2023 / ny$rate_2023),
  rate_2024 = sum(ny$cases_2024) / sum(ny$cases_2024 / ny$rate_2024))
nyc_note <- ny %>% filter(abbr == "NYC")
us <- bind_rows(us %>% filter(!abbr %in% c("NY_rest", "NYC")), ny_comb)

# Kazakhstan: official SDG indicator 3.3.2 (Bureau of National Statistics, MoH data)
# regions and cities by sex, 2020-2025; national total, urban, rural 2010-2025
kz     <- read.csv("kz_tb_regions.csv", stringsAsFactors = FALSE)
kz_nat <- read.csv("kz_tb_national.csv", stringsAsFactors = FALSE)

### Forecast: log-linear trend with 95% prediction interval ###
make_forecast <- function(d, n_fit = 10, h = 5) {
  d   <- d %>% filter(!is.na(inc), inc > 0) %>% arrange(year) %>% tail(n_fit)
  fit <- lm(log(inc) ~ year, data = d)
  new <- data.frame(year = (max(d$year) + 1):(max(d$year) + h))
  p   <- predict(fit, newdata = new, interval = "prediction", level = 0.95)
  list(fit  = fit,
       fc   = data.frame(new, est = exp(p[, "fit"]), lo = exp(p[, "lwr"]), hi = exp(p[, "upr"])),
       apc  = 100 * (exp(coef(fit)[["year"]]) - 1),
       used = d)
}

### Kazakhstan 2025 profile (WHO Global TB Report 2026, country profile) ###
kz_risk <- data.frame(
  factor = c("Alcohol use disorders", "Smoking", "Diabetes", "HIV", "Undernutrition"),
  est = c(1100, 920, 480, 320, 280),
  lo  = c(360, 200, 310, 200, 170),
  hi  = c(2300, 2200, 700, 470, 420))
kz_ind <- data.frame(
  Indicator = c("Estimated TB incidence, per 100,000 (95% UI)",
                "Estimated TB deaths (95% UI)",
                "Reduction in incidence rate since 2015",
                "Reduction in TB deaths since 2015",
                "RR-TB among new cases",
                "RR-TB among previously treated cases",
                "Estimated coverage of diagnosis and treatment",
                "New and recurrent cases with known HIV status",
                "HIV-positive among notified TB cases",
                "People with HIV-associated TB on ART",
                "Treatment success, drug-susceptible TB (2024 cohort)",
                "Treatment success, people with HIV (2024 cohort)",
                "Treatment success, RR-TB (2023 cohort)",
                "Households facing catastrophic costs (modelled, 2021)",
                "Domestic share of TB funding"),
  Value = c("40 (33-49)", "240 (170-330)", "48% (milestone 50%)", "69% (milestone 75%)",
            "32%", "56%", "95%", "98%", "316 (4%)", "299 (95%)",
            "90%", "80%", "71%", "25%", "98%"))

### UI ###
ui <- fluidPage(
  titlePanel("Tuberculosis trends: Kazakhstan, Central Asia and the USA"),
  sidebarLayout(
    sidebarPanel(
      selectInput("countries", "Countries",
                  choices = unname(focus),
                  selected = c("Kazakhstan", "United States of America"),
                  multiple = TRUE),
      sliderInput("years", "Years", min = yr_min, max = yr_max,
                  value = c(2000, yr_max), sep = ""),
      radioButtons("measure", "Measure",
                   c("Incidence per 100,000" = "inc",
                     "Mortality per 100,000" = "mort",
                     "HIV among TB patients, %" = "tbhiv",
                     "ART among HIV-positive TB patients, %" = "art")),
      checkboxInput("logy", "Log scale (compare low and high burden)", FALSE),
      hr(),
      selectInput("fc_country", "Forecast for", choices = unname(focus), selected = "Kazakhstan"),
      sliderInput("n_fit", "Years used for the trend", min = 5, max = 20, value = 10),
      width = 3
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Trends",
                 plotlyOutput("trend", height = 420),
                 p(em("Shaded band: WHO 95% uncertainty interval for incidence."))),
        tabPanel("Forecast",
                 plotlyOutput("fcplot", height = 420),
                 htmlOutput("fctext")),
        tabPanel("Maps",
                 fluidRow(
                   column(5, radioButtons("map_area", NULL,
                                          c("USA, states" = "us", "Kazakhstan, regions and cities" = "kz"),
                                          inline = TRUE)),
                   column(7,
                     conditionalPanel("input.map_area == 'us'",
                       radioButtons("map_year", NULL, c("2024" = "2024", "2023" = "2023"), inline = TRUE)),
                     conditionalPanel("input.map_area == 'kz'",
                       fluidRow(
                         column(6, selectInput("kz_year", NULL, choices = 2025:2020, selected = 2025)),
                         column(6, radioButtons("kz_sex", NULL, c("Both sexes", "Men", "Women"), inline = TRUE)))))),
                 plotlyOutput("map", height = 480),
                 htmlOutput("mapnote")),
        tabPanel("Kazakhstan 2025",
                 h4("Notified TB incidence (official) vs WHO estimate, Kazakhstan"),
                 checkboxGroupInput("kz_groups", NULL,
                                    c("Total", "Urban", "Rural", "Men", "Women"),
                                    selected = c("Total", "Urban", "Rural"), inline = TRUE),
                 plotlyOutput("kznat", height = 360),
                 p(em("Official rate: notified new and relapse cases (Bureau of National Statistics, SDG 3.3.2).",
                      "WHO estimate includes cases that were not notified, so it is higher.")),
                 h4("TB cases attributable to risk factors, Kazakhstan, 2025"),
                 plotlyOutput("riskplot", height = 320),
                 h4("Key indicators, 2025"),
                 tableOutput("kzind"),
                 p(em("Source: WHO Global Tuberculosis Report 2026, country profile for Kazakhstan."))),
        tabPanel("Summary table", tableOutput("summary")),
        tabPanel("About",
                 p("Data: WHO Global Tuberculosis Programme, country TB burden estimates."),
                 p("Estimates are modelled by WHO, not notified case counts, and are revised each year."),
                 p("ART coverage: WHO TB notifications, HIV-positive new and relapse TB patients on ART",
                   "(newrel_art / newrel_hivpos from 2015; hiv_art / hivtest_pos before 2015)."),
                 p("Forecast: log-linear regression on the most recent years, 95% prediction interval.",
                   "It assumes the recent trend continues; shocks such as COVID-19 disruptions are not modelled."),
                 p("Author: Aigerim Azamatova, MS Epidemiology candidate, University at Albany, SUNY."))
      ),
      width = 9
    )
  )
)

### Server ###
server <- function(input, output, session) {

  sel <- reactive({
    tb %>% filter(country %in% input$countries,
                  year >= input$years[1], year <= input$years[2])
  })

  output$trend <- renderPlotly({
    d <- sel()
    validate(need(nrow(d) > 0, "Choose at least one country."))
    lab <- switch(input$measure,
                  inc   = "TB incidence per 100,000",
                  mort  = "TB mortality per 100,000",
                  tbhiv = "TB patients with HIV (%)",
                  art   = "HIV-positive TB patients on ART (%)")
    is_pct <- input$measure %in% c("tbhiv", "art")

    # yearly change and hover text (% change for rates, percentage points for tbhiv)
    d <- d %>% group_by(country) %>% arrange(year) %>%
      mutate(value = .data[[input$measure]],
             chg   = if (is_pct) value - lag(value) else 100 * (value / lag(value) - 1),
             tip   = paste0(country, ", ", year,
                            "<br>", round(value, 1), if (is_pct) "%" else " per 100,000",
                            if (input$measure == "inc")
                              paste0(" (95% UI ", round(inc_lo), "-", round(inc_hi), ")") else "",
                            "<br>Change from previous year: ",
                            ifelse(is.na(chg), "n/a",
                                   paste0(sprintf("%+.1f", chg), if (is_pct) " pp" else "%")))) %>%
      filter(!is.na(value)) %>%
      ungroup()
    validate(need(nrow(d) > 0, "No data for this measure in the WHO file."))

    g <- ggplot(d, aes(year, value, colour = country, group = country))
    if (input$measure == "inc") {
      g <- g + geom_ribbon(aes(ymin = inc_lo, ymax = inc_hi, fill = country),
                           alpha = 0.15, colour = NA)
    }
    g <- g + geom_line(linewidth = 1) + geom_point(aes(text = tip), size = 1.5) +
      labs(x = NULL, y = lab, colour = NULL, fill = NULL) +
      theme_minimal(base_size = 14)
    if (input$logy) g <- g + scale_y_log10()

    ggplotly(g, tooltip = "text") %>%
      layout(legend = list(orientation = "h", y = -0.15))
  })

  fc <- reactive({
    make_forecast(tb %>% filter(country == input$fc_country), n_fit = input$n_fit)
  })

  output$fcplot <- renderPlotly({
    f    <- fc()
    hist <- tb %>% filter(country == input$fc_country) %>%
      mutate(tip = paste0(year, ": ", round(inc, 1), " per 100,000"))
    fcd  <- f$fc %>%
      mutate(tip = paste0(year, " (forecast): ", round(est, 1),
                          "<br>95% PI ", round(lo), "-", round(hi)))
    g <- ggplot() +
      geom_ribbon(data = fcd, aes(year, ymin = lo, ymax = hi), fill = "steelblue", alpha = 0.2) +
      geom_line(data = hist, aes(year, inc), linewidth = 1, colour = "grey30") +
      geom_point(data = hist, aes(year, inc, text = tip), colour = "grey30", size = 1.5) +
      geom_line(data = fcd, aes(year, est), colour = "steelblue", linewidth = 1, linetype = "dashed") +
      geom_point(data = fcd, aes(year, est, text = tip), colour = "steelblue", size = 2) +
      labs(x = NULL, y = "TB incidence per 100,000", title = input$fc_country) +
      theme_minimal(base_size = 14)
    ggplotly(g, tooltip = "text")
  })

  output$fctext <- renderUI({
    f    <- fc()
    last <- tail(f$fc, 1)
    HTML(sprintf(
      "<p>Average annual change over the last %d years: <b>%.1f%%</b>.<br>
       Projected incidence in %d: <b>%.0f</b> per 100,000 (95%% PI %.0f to %.0f).</p>",
      nrow(f$used), f$apc, last$year, last$est, last$lo, last$hi))
  })

  output$map <- renderPlotly({
    yr <- input$map_year
    if (input$map_area == "us") {
      d <- us %>% mutate(rate  = .data[[paste0("rate_", yr)]],
                         cases = .data[[paste0("cases_", yr)]],
                         tip   = paste0(area, "<br>", sprintf("%.1f", rate),
                                        " per 100,000<br>", cases, " cases"))
      plot_ly(d, type = "choropleth", locationmode = "USA-states",
              locations = ~abbr, z = ~rate, text = ~tip, hoverinfo = "text",
              colorscale = "Reds", zmin = 0,
              colorbar = list(title = "per 100,000")) %>%
        layout(geo = list(scope = "usa"),
               title = paste0("TB incidence by state, USA, ", yr))
    } else {
      yr <- input$kz_year
      d <- kz %>% filter(year == as.integer(yr), sex == input$kz_sex, !is.na(rate))
      validate(need(nrow(d) > 0, "No regional data for this year."))
      d <- d %>% mutate(tip = paste0(region, " (", center, ")<br>", sex, ", ", year, ": ",
                                     sprintf("%.1f", rate), " per 100,000"))
      plot_ly(d, type = "scattergeo", mode = "markers",
              lat = ~lat, lon = ~lon, text = ~tip, hoverinfo = "text",
              marker = list(size = ~sqrt(rate) * 5, color = ~rate, colorscale = "Reds",
                            cmin = 0, cmax = max(kz$rate, na.rm = TRUE), showscale = TRUE, line = list(color = "grey40", width = 0.5),
                            colorbar = list(title = "per 100,000"))) %>%
        layout(geo = list(scope = "asia", showcountries = TRUE, countrycolor = "grey60",
                          showland = TRUE, landcolor = "grey95",
                          lonaxis = list(range = c(45, 88)), lataxis = list(range = c(39, 56))),
               title = paste0("TB incidence by region, Kazakhstan, ", input$kz_sex, ", ", yr))
    }
  })

  output$mapnote <- renderUI({
    if (input$map_area == "us") {
      n <- nyc_note
      HTML(sprintf("<p><small>Source: CDC, Reported Tuberculosis in the United States, 2024.
        New York combines New York City and the rest of the state; New York City alone:
        %.1f per 100,000 in %s.</small></p>",
        n[[paste0("rate_", input$map_year)]], input$map_year))
    } else {
      HTML("<p><small>Source: Bureau of National Statistics of Kazakhstan, SDG indicator 3.3.2
        (Ministry of Health data), updated 31 December 2025. The source gives regional rates by sex only;
        the both-sexes rate is our weighted average of the male and female rates, using mean annual
        population by sex (BNS indicator 611101). This method reproduces the official national rate
        for 2021-2025 within 0.1.
        Abai, Zhetysu and Ulytau regions were created in 2022; before that their areas were part of
        East Kazakhstan, Almaty and Karaganda regions. 2019 regional values in the source are
        implausible and are not shown. Points mark regional centres.</small></p>")
    }
  })

  output$riskplot <- renderPlotly({
    d <- kz_risk %>% mutate(factor = reorder(factor, est),
                            tip = paste0(factor, ": ", est, " cases (95% UI ", lo, "-", hi, ")"))
    g <- ggplot(d, aes(est, factor, text = tip)) +
      geom_col(fill = "#C0504D", width = 0.6) +
      geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0.2, colour = "grey30") +
      labs(x = "Estimated TB cases attributable, 2025", y = NULL) +
      theme_minimal(base_size = 13)
    ggplotly(g, tooltip = "text")
  })

  output$kzind <- renderTable(kz_ind)

  output$kznat <- renderPlotly({
    who <- tb %>% filter(iso3 == "KAZ", year >= 2010) %>%
      transmute(group = "WHO estimate", year, rate = inc)
    d <- kz_nat %>% filter(group %in% input$kz_groups) %>% bind_rows(who) %>%
      mutate(tip = paste0(group, ", ", year, ": ", round(rate, 1), " per 100,000"))
    g <- ggplot(d, aes(year, rate, colour = group, group = group)) +
      geom_line(aes(linetype = group == "WHO estimate"), linewidth = 1, show.legend = FALSE) +
      geom_point(aes(text = tip), size = 1.5) +
      labs(x = NULL, y = "TB incidence per 100,000", colour = NULL) +
      theme_minimal(base_size = 13)
    ggplotly(g, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.15))
  })

  output$summary <- renderTable({
    sel() %>% group_by(country) %>% arrange(year) %>%
      summarise(`First year` = first(year),
                `Incidence, first year` = round(first(inc)),
                `Last year` = last(year),
                `Incidence, last year` = round(last(inc)),
                `Change, %` = round(100 * (last(inc) / first(inc) - 1)),
                .groups = "drop")
  })
}

shinyApp(ui, server)
