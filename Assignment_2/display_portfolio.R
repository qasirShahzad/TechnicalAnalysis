# ==============================================================================
# BDA400 / Data Science Tools and Techniques — Assignment 2
# Technical Analysis using R, Preliminary Stage (5%)
#
# Student Name : Qasir Shahzad
# Student ID   : 664432743
# Institution  : CDI College
# File         : Assignment_2/display_portfolio.R
# Purpose      : Custom Display Utilities & Yahoo-Finance-Style Visualizations
# ==============================================================================

source("stock_data_stats.R")

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
  library(scales)
})

dir.create("data", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
dir.create("screenshots", showWarnings = FALSE, recursive = TRUE)

#' Print a Yahoo-Finance-inspired quote card and recent OHLCV snapshot
print_quote_card <- function(df, st, n_rows = 4) {
  cat("------------------------------------------------------------------------------\n")
  cat(sprintf("  SYMBOL: %-5s | Last Close: $%-7.2f | 2024 Return: %+.2f%%\n",
              st$Symbol, st$Last_Close, st$Return_2024_Pct))
  cat(sprintf("  52W Range: $%.2f – $%.2f | Avg Daily Volume: %s\n",
              st$Period_Low, st$Period_High, format(st$Avg_Daily_Volume, big.mark = ",")))
  cat(sprintf("  Mean: $%.2f | Median: $%.2f | Mode ($1 bin): $%.0f | Std Dev: $%.2f\n",
              st$Mean_Close, st$Median_Close, st$Mode_Close, st$Std_Dev_Close))
  cat(sprintf("  Moving Averages: SMA(10) = $%.2f | SMA(30) = $%.2f\n",
              st$Latest_SMA_10, st$Latest_SMA_30))
  cat("------------------------------------------------------------------------------\n")
  cat(sprintf("  Latest %d Daily Trading Bars (OHLCV + Moving Averages):\n", n_rows))
  print(utils::tail(df[, c("Date", "Open", "High", "Low", "Close", "Volume", "SMA_10", "SMA_30")], n_rows),
        row.names = FALSE)
  cat("\n")
}

#' Display all imported stock data frames and consolidated statistical table
render_console_report <- function(stock_list, stats_obj) {
  cat("==============================================================================\n")
  cat("  BDA400 ASSIGNMENT 2 — 2024 PORTFOLIO DATA & STATISTICAL SUMMARY\n")
  cat("  Student: Qasir Shahzad (ID: 664432743) | Source: Yahoo Finance (quantmod)\n")
  cat("==============================================================================\n\n")

  for (sym in names(stock_list)) {
    print_quote_card(stock_list[[sym]], stats_obj$by_symbol[[sym]], n_rows = 4)
  }

  cat("==============================================================================\n")
  cat("  CONSOLIDATED PORTFOLIO STATISTICS TABLE (META, JPM, NFLX, AMD, COST)\n")
  cat("==============================================================================\n")
  print(stats_obj$table[, c(
    "Symbol", "Trading_Days", "Last_Close", "Mean_Close", "Median_Close",
    "Mode_Close", "Std_Dev_Close", "Latest_SMA_10", "Latest_SMA_30", "Return_2024_Pct"
  )], row.names = FALSE)
}

# Emerald-Teal Financial Chart Theme
qasir_theme <- function(show_x = TRUE) {
  th <- ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "#FFFFFF", color = NA),
      panel.background = ggplot2::element_rect(fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.5),
      panel.grid.major = ggplot2::element_line(color = "#E2E8F0", linewidth = 0.35),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title       = ggplot2::element_text(face = "bold", size = 12, color = "#064E3B"),
      plot.subtitle    = ggplot2::element_text(size = 9.2, color = "#475569"),
      axis.title       = ggplot2::element_text(face = "bold", size = 9.5, color = "#334155"),
      legend.position  = "top",
      legend.title     = ggplot2::element_blank()
    )
  if (!show_x) {
    th <- th + ggplot2::theme(axis.title.x = ggplot2::element_blank(), axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank())
  }
  th
}

#' Build Yahoo-Finance-style price + SMA(10)/SMA(30) + Volume panel chart
build_stock_display_chart <- function(df, st) {
  df$BarDir <- ifelse(df$Close >= df$Open, "Up", "Down")

  p_top <- ggplot2::ggplot(df, ggplot2::aes(x = Date)) +
    ggplot2::geom_hline(yintercept = st$Mean_Close, linetype = "dotted", color = "#64748B", linewidth = 0.6) +
    ggplot2::geom_area(ggplot2::aes(y = Close), fill = "#0F766E", alpha = 0.13) +
    ggplot2::geom_line(ggplot2::aes(y = Close, color = "Close Price"), linewidth = 0.95) +
    ggplot2::geom_line(data = df[!is.na(df$SMA_10), ], ggplot2::aes(y = SMA_10, color = "10-Day SMA"), linewidth = 0.85) +
    ggplot2::geom_line(data = df[!is.na(df$SMA_30), ], ggplot2::aes(y = SMA_30, color = "30-Day SMA"), linewidth = 0.95, linetype = "dashed") +
    ggplot2::scale_color_manual(values = c("Close Price" = "#064E3B", "10-Day SMA" = "#D97706", "30-Day SMA" = "#0284C7")) +
    ggplot2::scale_y_continuous(labels = scales::dollar_format()) +
    ggplot2::labs(
      title = sprintf("%s — Yahoo Finance Style Price, Moving Averages & Summary (2024)", st$Symbol),
      subtitle = sprintf("Last: $%.2f (%+.2f%%) | Mean: $%.2f (dotted) | Median: $%.2f | Mode: $%.0f | SD: $%.2f",
                         st$Last_Close, st$Return_2024_Pct, st$Mean_Close, st$Median_Close, st$Mode_Close, st$Std_Dev_Close),
      y = "Price (USD)"
    ) +
    qasir_theme(show_x = FALSE)

  p_vol <- ggplot2::ggplot(df, ggplot2::aes(x = Date, y = Volume, fill = BarDir)) +
    ggplot2::geom_col(alpha = 0.75, show.legend = FALSE) +
    ggplot2::scale_fill_manual(values = c("Up" = "#059669", "Down" = "#DC2626")) +
    ggplot2::scale_y_continuous(labels = scales::label_number(scale_cut = scales::cut_short_scale())) +
    ggplot2::scale_x_date(date_labels = "%b %Y") +
    ggplot2::labs(y = "Volume", x = "Date") +
    qasir_theme(show_x = TRUE)

  (p_top / p_vol) + patchwork::plot_layout(heights = c(2.7, 1.0))
}

if (sys.nframe() == 0) {
  stocks <- load_stock_data("portfolio.txt", from_date = "2024-01-01", to_date = "2024-12-31")
  stats_obj <- summarize_portfolio_stats(stocks)

  sink("outputs/02_portfolio_display_log.txt", split = TRUE)
  render_console_report(stocks, stats_obj)
  sink()

  utils::write.csv(stats_obj$table, "data/portfolio_statistics_2024.csv", row.names = FALSE)
  for (sym in names(stocks)) {
    utils::write.csv(stocks[[sym]], sprintf("data/%s_ohlcv_2024.csv", sym), row.names = FALSE)
  }

  # Chart 1: META Yahoo-Finance-Style Price + Moving Averages + Volume
  fig1 <- build_stock_display_chart(stocks[["META"]], stats_obj$by_symbol[["META"]])
  ggplot2::ggsave("screenshots/fig_01_meta_yahoo_style_display.png", fig1, width = 11.2, height = 6.2, dpi = 220, bg = "#FFFFFF")

  # Chart 2: Faceted 5-Stock Portfolio Overview (Close + 30-Day SMA)
  combined_df <- do.call(rbind, stocks)
  fig2 <- ggplot2::ggplot(combined_df, ggplot2::aes(x = Date)) +
    ggplot2::geom_line(ggplot2::aes(y = Close, color = "Close Price"), linewidth = 0.8) +
    ggplot2::geom_line(data = combined_df[!is.na(combined_df$SMA_30), ],
                       ggplot2::aes(y = SMA_30, color = "30-Day SMA"), linewidth = 0.9) +
    ggplot2::facet_wrap(~ Symbol, scales = "free_y", ncol = 2) +
    ggplot2::scale_color_manual(values = c("Close Price" = "#064E3B", "30-Day SMA" = "#D97706")) +
    ggplot2::scale_y_continuous(labels = scales::dollar_format()) +
    ggplot2::scale_x_date(date_labels = "%b") +
    ggplot2::labs(
      title = "2024 Portfolio Holdings Overview — Daily Close & 30-Day Moving Average",
      subtitle = "Loaded dynamically from portfolio.txt via load_stock_data() | Qasir Shahzad (ID: 664432743)",
      x = "Date (2024)", y = "Price (USD)"
    ) +
    qasir_theme(show_x = TRUE)
  ggplot2::ggsave("screenshots/fig_02_portfolio_faceted_2024.png", fig2, width = 11.2, height = 7.4, dpi = 220, bg = "#FFFFFF")

  # Chart 3: Return vs. Closing Price Standard Deviation Comparison
  st <- stats_obj$table
  pal <- c("META" = "#0F766E", "JPM" = "#0284C7", "NFLX" = "#059669", "AMD" = "#DC2626", "COST" = "#D97706")

  p_ret <- ggplot2::ggplot(st, ggplot2::aes(x = reorder(Symbol, Return_2024_Pct), y = Return_2024_Pct, fill = Symbol)) +
    ggplot2::geom_col(width = 0.58, show.legend = FALSE) +
    ggplot2::geom_hline(yintercept = 0, color = "#334155", linewidth = 0.45) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%+.1f%%", Return_2024_Pct),
                                    vjust = ifelse(Return_2024_Pct >= 0, -0.35, 1.35)),
                       fontface = "bold", size = 3.4) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.18, 0.16))) +
    ggplot2::labs(title = "2024 Total Return (%)", x = "Stock Symbol", y = "Return (%)") +
    qasir_theme(show_x = TRUE)

  p_sd <- ggplot2::ggplot(st, ggplot2::aes(x = reorder(Symbol, Std_Dev_Close), y = Std_Dev_Close, fill = Symbol)) +
    ggplot2::geom_col(width = 0.58, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("$%.2f", Std_Dev_Close)), vjust = -0.35, fontface = "bold", size = 3.4) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::scale_y_continuous(labels = scales::dollar_format(), expand = ggplot2::expansion(mult = c(0, 0.16))) +
    ggplot2::labs(title = "Closing Price Standard Deviation ($)", x = "Stock Symbol", y = "Std. Dev. ($)") +
    qasir_theme(show_x = TRUE)

  fig3 <- (p_ret | p_sd) +
    patchwork::plot_annotation(
      title = "2024 Portfolio Statistical Comparison — Annual Return vs. Price Dispersion",
      subtitle = "Computed via calculate_statistics() for META, JPM, NFLX, AMD, and COST | Qasir Shahzad (ID: 664432743)",
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 12.6, color = "#064E3B"),
        plot.subtitle = ggplot2::element_text(size = 9.4, color = "#475569")
      )
    )
  ggplot2::ggsave("screenshots/fig_03_portfolio_stats_2024.png", fig3, width = 11.2, height = 4.9, dpi = 220, bg = "#FFFFFF")

  cat("\nQASIR ASSIGNMENT 2 DATA, STATISTICS, LOGS & VISUALIZATIONS COMPLETE!\n")
}
