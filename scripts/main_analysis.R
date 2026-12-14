# Практичне заняття №2
# Гладишенко Володимир, ФРМ-501
# Аналіз фінансових ризиків VaR та ES

# 1. Встановлення та підключення пакетів

packages <- c("quantmod", "PerformanceAnalytics", "ggplot2")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}

library(quantmod)
library(PerformanceAnalytics)
library(ggplot2)

# 2. Період дослідження та вибір активів

end_date <- Sys.Date()
start_date <- seq(end_date, by = "-3 years", length.out = 2)[2]

tickers <- c("AAPL", "^GSPC")
assets <- c("Apple (AAPL)", "S&P 500")

results <- data.frame()
all_returns <- data.frame()
all_prices <- data.frame()

# 3. Завантаження даних та розрахунок ризиків

for (i in seq_along(tickers)) {
  
  quotes <- getSymbols(
    tickers[i],
    src = "yahoo",
    from = start_date,
    to = end_date,
    auto.assign = FALSE
  )
  
  prices <- na.omit(Ad(quotes))
  
  returns <- na.omit(
    Return.calculate(prices, method = "log")
  )
  
  r <- as.numeric(returns)
  
  # Історичний VaR
  
  q95 <- as.numeric(quantile(r, 0.05))
  q99 <- as.numeric(quantile(r, 0.01))
  
  var_hist_95 <- -q95
  var_hist_99 <- -q99
  
  # Параметричний VaR
  
  var_norm_95 <- -qnorm(0.05, mean(r), sd(r))
  var_norm_99 <- -qnorm(0.01, mean(r), sd(r))
  
  # Expected Shortfall 95%
  
  es_95 <- -mean(r[r <= q95])
  
  # Таблиця результатів у відсотках
  
  results <- rbind(results, data.frame(
    Asset = assets[i],
    Historical_VaR_95 = var_hist_95 * 100,
    Historical_VaR_99 = var_hist_99 * 100,
    Parametric_VaR_95 = var_norm_95 * 100,
    Parametric_VaR_99 = var_norm_99 * 100,
    ES_95 = es_95 * 100
  ))
  
  all_returns <- rbind(all_returns, data.frame(
    Asset = assets[i],
    Date = as.Date(index(returns)),
    Return = r * 100
  ))
  
  all_prices <- rbind(all_prices, data.frame(
    Asset = assets[i],
    Date = as.Date(index(prices)),
    Adjusted_Close = as.numeric(prices)
  ))
}

# 4. Побудова гістограм

limits <- rbind(
  data.frame(
    Asset = results$Asset,
    VaR = -results$Historical_VaR_95,
    Level = "Historical VaR 95%"
  ),
  data.frame(
    Asset = results$Asset,
    VaR = -results$Historical_VaR_99,
    Level = "Historical VaR 99%"
  )
)

chart <- ggplot(all_returns, aes(x = Return)) +
  geom_histogram(
    bins = 50,
    fill = "steelblue",
    color = "white"
  ) +
  geom_vline(
    data = limits,
    aes(xintercept = VaR, color = Level),
    linewidth = 1,
    linetype = "dashed"
  ) +
  scale_color_manual(values = c(
    "Historical VaR 95%" = "orange",
    "Historical VaR 99%" = "red"
  )) +
  facet_wrap(~Asset, ncol = 1) +
  labs(
    title = "Daily Returns and Value at Risk",
    subtitle = "Apple and S&P 500",
    x = "Daily log return (%)",
    y = "Frequency",
    color = "Risk level"
  ) +
  theme_minimal()

print(chart)

# 5. Збереження результатів

ggsave(
  "data/var_chart.png",
  plot = chart,
  width = 10,
  height = 8,
  dpi = 300
)

write.csv(
  results,
  "data/risk_results.csv",
  row.names = FALSE
)

write.csv(
  all_returns,
  "data/daily_returns.csv",
  row.names = FALSE
)

write.csv(
  all_prices,
  "data/daily_prices.csv",
  row.names = FALSE
)

# 6. Виведення результатів

print(results, digits = 4)

cat("\nAnalysis completed successfully!\n")