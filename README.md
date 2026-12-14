# TB Trends Dashboard: Kazakhstan, Central Asia, USA

An interactive R Shiny dashboard on tuberculosis (TB) trends in Kazakhstan, compared with Kyrgyzstan, Uzbekistan, Tajikistan, Turkmenistan, Russia and the USA.

**Live app:** [https://01a274ca-60c5-1d84-5518-3b806243dda4.share.connect.posit.cloud/]

The project started as my final project for EPI 503 (MS in Epidemiology, University at Albany, SUNY) and was extended into a dashboard.

## What the dashboard shows

| Tab | Content |
|---|---|
| Trends | WHO estimates of TB incidence, TB mortality, HIV among TB cases and ART coverage, 2000 to the latest year. Hover shows the value, 95% uncertainty interval and change from the previous year. Log scale option. |
| Forecast | Log-linear trend fitted to the last N years (user choice), with a 95% prediction interval and the annual percent change. |
| Maps | TB incidence by US state (CDC, 2023–2024) and by region of Kazakhstan (2020–2025), for both sexes, men or women. |
| Kazakhstan 2025 | Official notified TB incidence 2010–2025 (total, urban, rural, men, women) next to the WHO estimate; TB cases attributable to risk factors; key indicators from the WHO country profile. |
| Summary table | Latest values by country. |

## Data sources

- **WHO Global TB Programme**: TB burden estimates and case notifications (downloaded by the app on first run).
- **WHO TB country profile, Kazakhstan** (2025 estimates).
- **US CDC**: Reported Tuberculosis in the United States, 2024, rates by reporting area.
- **Bureau of National Statistics of Kazakhstan**: SDG indicator 3.3.2, TB incidence per 100,000 (Ministry of Health data, updated 31 December 2025).
- **Bureau of National Statistics of Kazakhstan**: indicator 611101, population at the beginning of the year, by region and sex.

## Methods notes

- The official source gives regional TB rates for men and women only. The both-sexes regional rate is a weighted average of the two, using mean annual population by sex. This method reproduces the official national rate for 2021–2025 within 0.1 per 100,000.
- 2019 regional values in the SDG 3.3.2 file are implausible (e.g. negative or above 1,000 per 100,000) and are not shown.
- Abai, Zhetysu and Ulytau regions were created in 2022, so they have no rates before that year.
- New York State combines New York City and the rest of the state.
- Official notified incidence is lower than the WHO estimate because WHO also counts cases that were not notified.

## Files

| File | Description |
|---|---|
| `app.R` | Shiny app |
| `us_tb_states.csv` | TB cases and rates by US state, 2023–2024 |
| `kz_tb_regions.csv` | TB rates by region of Kazakhstan, by sex, 2020–2025, with regional centre coordinates |
| `kz_tb_national.csv` | National TB rates for Kazakhstan, 2010–2025 |
| `TB_burden_countries.csv`, `TB_notifications.csv` | WHO data (created on first run) |

## Run locally

```r
install.packages(c("shiny", "ggplot2", "dplyr", "plotly"))
shiny::runApp("path/to/folder")
```

## Author

Aigerim Azamatova, MS in Epidemiology candidate, University at Albany, SUNY
ORCID: [0009-0000-0383-5896](https://orcid.org/0009-0000-0383-5896)
