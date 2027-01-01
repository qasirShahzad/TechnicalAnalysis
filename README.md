# TechnicalAnalysis — BDA400 Technical Analysis Project Repository

> **Student Name:** Qasir Shahzad | **Student ID:** 664432743  
> **Course:** BDA400 / Data Science Tools and Techniques — CDI College  
> **Repository:** https://github.com/qasirShahzad/TechnicalAnalysis

---

## Repository Structure

This repository hosts the three-stage BDA400 Technical Analysis project organized by assignment subdirectories:

- **[`Assignment_2/`](Assignment_2/)** — **Preliminary Stage (5%):** GitHub & R/RStudio setup, CRAN package verification (`setup_packages.R`), 2024 5-stock portfolio configuration (`portfolio.txt`: `META`, `JPM`, `NFLX`, `AMD`, `COST`), Yahoo Finance OHLCV import & statistical functions (`stock_data_stats.R`), Yahoo-Finance-style displays & charts (`display_portfolio.R`), and MS-Word (`.docx`) + PDF reports.

![META 2024 Yahoo Finance Style Display](Assignment_2/screenshots/fig_01_meta_yahoo_style_display.png)

---

## Verified 2024 Portfolio Statistics (`portfolio.txt`)

| Symbol | Trading Days | Last Close | Mean | Median | Mode ($1 bin) | Std. Dev. | Latest SMA(10) | Latest SMA(30) | 2024 Return |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **META** | 252 | $585.51 | $509.25 | $504.74 | $496 | $62.13 | $598.50 | $595.48 | **+69.08%** |
| **JPM** | 252 | $239.71 | $205.20 | $202.55 | $199 | $21.32 | $238.33 | $242.80 | **+39.30%** |
| **NFLX** | 252 | $89.13 | $67.15 | $64.78 | $61 | $11.02 | $90.87 | $90.26 | **+90.25%** |
| **AMD** | 252 | $120.79 | $157.66 | $157.62 | $160 | $18.14 | $122.89 | $131.80 | **-12.84%** |
| **COST** | 252 | $916.27 | $823.96 | $845.82 | $732 | $91.24 | $949.87 | $964.38 | **+40.82%** |

---

## Quick Start

```bash
cd Assignment_2
Rscript setup_packages.R
Rscript display_portfolio.R
```
