# Portfolio Dashboards

A collection of interactive data dashboards built by **Ezequiel Bassa** — Senior Data Scientist & Sociologist. Each project combines synthetic or real-world datasets with professional-grade visualizations, deployed as live web applications and embedded in [ezequielbassa.com](https://ezequielbassa.com).

Every dashboard ships with a documented **5-pillar QA process** — data-integrity rules (`validate`), unit tests, performance benchmarks, a UAT checklist and a stakeholder QA report — because a number is only useful if you can trust it.

---

## Dashboards

### 1 — Maritime Workplace Climate Survey 2026
> `maritime-climate-dashboard/`

An interactive R Shiny dashboard analyzing workplace climate across a Tier-1 Global Maritime Logistics Company operating in 10 countries throughout the Americas.

| | |
|---|---|
| **Live app** | [ezequielbassa.shinyapps.io/maritime-climate-dashboard](https://ezequielbassa.shinyapps.io/maritime-climate-dashboard) |
| **Dataset** | 12,500 employees × 30 columns (synthetic, seed=42) |
| **Stack** | Python · R · Shiny · bslib · plotly · DT |
| **Tabs** | Overview · Climate Indicators · Department Analysis · Regional View · Workforce Profile · Open Comments · Americas Map |
| **QA** | 21 validation rules · 28/28 unit tests PASS · 0 duplicate IDs · 8 performance benchmarks · 28-case UAT checklist |

### 2 — Americas Health Core Indicators 2025
> `Epidemiology/`

An interactive R Shiny dashboard exploring PAHO's Core Health Indicators across 49 countries and territories in the Americas, covering demography, mortality, maternal & child health, communicable diseases, NCD risk factors, and health systems.

| | |
|---|---|
| **Live app** | [ezequielbassa.shinyapps.io/3Epidemiology](https://ezequielbassa.shinyapps.io/3Epidemiology/) |
| **Dataset** | PAHO/EIH Open Data — Core Indicators 2025 · 49 countries/territories |
| **Stack** | R · Shiny · bslib · shinyWidgets · plotly · DT |
| **Tabs** | Overview · Trend Explorer · Country Profile · Disease Burden · Maternal & Child · Health System |
| **QA** | 21 validation rules · 0 violations across 337,970 records · 25/25 unit tests PASS · 1 data bug found and fixed |

---

## Tech Stack

| Layer | Tools |
|---|---|
| Data generation | Python, pandas, numpy, faker |
| Dashboard | R, Shiny, bslib, plotly, DT, dplyr, ggplot2 |
| Deployment | shinyapps.io |
| Portfolio | Framer (iframe embed) |
| Data quality | validate, testthat-style unit tests, performance benchmarks, officer (Word QA reports) |
| Version control | GitHub |

---

## AI Assistance

Projects in this repository were developed with the assistance of **Claude Code** (Anthropic).

---

## Author

**Ezequiel Bassa** — Senior Data Scientist & Sociologist
[ezequielbassa.com](https://ezequielbassa.com) · [LinkedIn](https://www.linkedin.com/in/ezequielbassa) · [github.com/ezequielbassa](https://github.com/ezequielbassa)
