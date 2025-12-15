# 修改后的完整脚本：缓存 + 对数收益率 ARIMA + 蒙特卡洛模拟 + 导出
# 依赖包
library(riingo)      # Tiingo API 接口（可选）
library(quantmod)
library(ggplot2)
library(tidyverse)
library(forecast)
library(tseries)
library(patchwork)
library(lubridate)
library(writexl)     # 保存 xlsx
library(scales)      # 刻度格式化

# -------------------------
# 参数与缓存文件名
# -------------------------
stock_symbols <- c("AAPL", "MSFT", "NVDA", "TSLA", "TSM",
                   "GOOGL", "INTC", "BABA", "BILI", "NIO")
start_date <- Sys.Date() - 30
end_date <- Sys.Date()
cache_csv <- "stock_data_raw.csv"
cache_rds <- "stock_data_raw.rds"
cache_xlsx <- "stock_data_raw.xlsx"

# 可调参数
forecast_horizon <- 7    # 预测天数
n_sims <- 500            # 蒙特卡洛模拟路径数
plot_sims_to_show <- 100 # fan chart 中绘制的模拟路径数（避免过多线条）

set.seed(123) # 可复现

# -------------------------
# 1. 数据获取或加载缓存
# -------------------------
cat("开始数据获取或加载缓存...\n")
if (file.exists(cache_rds)) {
  cat("加载本地 RDS 缓存:", cache_rds, "...\n")
  stock_data <- readRDS(cache_rds)
} else if (file.exists(cache_csv)) {
  cat("加载本地 CSV 缓存:", cache_csv, "...\n")
  stock_data <- read.csv(cache_csv, stringsAsFactors = FALSE) %>%
    mutate(date = as.Date(date))
} else {
  # 尝试从 Tiingo 获取，若失败则生成模拟数据
  tryCatch({
    cat("从 Tiingo API 获取数据...\n")
    stock_data <- map_dfr(stock_symbols, function(sym) {
      cat("获取", sym, "的数据...\n")
      prices <- riingo_prices(sym, start_date = start_date, end_date = end_date)
      prices$symbol <- sym
      prices$date <- as.Date(prices$date)
      return(prices)
    })
    # 缓存
    saveRDS(stock_data, cache_rds)
    write.csv(stock_data, cache_csv, row.names = FALSE)
    write_xlsx(stock_data, cache_xlsx)
    cat("数据获取并缓存成功。\n")
  }, error = function(e) {
    cat("API 获取失败:", e$message, "\n")
    cat("使用模拟数据作为备用演示...\n")
    dates <- seq.Date(from = start_date, to = end_date, by = "day")
    stock_data <- map_dfr(stock_symbols, function(sym) {
      n_days <- length(dates)
      base_price <- runif(1, 50, 500)
      prices <- numeric(n_days); prices[1] <- base_price
      for (i in 2:n_days) {
        daily_return <- rnorm(1, mean = 0, sd = 0.02)
        prices[i] <- prices[i-1] * (1 + daily_return)
      }
      data.frame(
        date = dates,
        close = prices,
        high = prices * (1 + runif(n_days, 0, 0.05)),
        low = prices * (1 - runif(n_days, 0, 0.05)),
        open = prices * (1 + rnorm(n_days, 0, 0.01)),
        volume = runif(n_days, 1e6, 1e8),
        symbol = sym
      )
    })
    saveRDS(stock_data, cache_rds)
    write.csv(stock_data, cache_csv, row.names = FALSE)
    write_xlsx(stock_data, cache_xlsx)
  })
}

# -------------------------
# 2. 数据预处理
# -------------------------
cat("进行数据预处理...\n")
stock_data <- stock_data %>%
  mutate(date = as.Date(date)) %>%
  arrange(symbol, date)

stock_data <- stock_data %>%
  group_by(symbol) %>%
  arrange(date) %>%
  mutate(
    daily_return = (close - lag(close)) / lag(close),
    log_return = log(close / lag(close))
  ) %>%
  ungroup()

stock_data_clean <- stock_data %>%
  filter(!is.na(close) & !is.na(daily_return))

cat("清理后的数据维度:", dim(stock_data_clean), "\n")

# -------------------------
# 3. 基本统计分析
# -------------------------
stats_summary <- stock_data_clean %>%
  group_by(symbol) %>%
  summarise(
    观测天数 = n(),
    最终价格 = round(last(close), 2),
    价格均值 = round(mean(close, na.rm = TRUE), 2),
    价格标准差 = round(sd(close, na.rm = TRUE), 2),
    日均收益率 = round(mean(daily_return, na.rm = TRUE) * 100, 4),
    收益率波动率 = round(sd(daily_return, na.rm = TRUE) * 100, 4),
    夏普比率 = round(mean(daily_return, na.rm = TRUE) / sd(daily_return, na.rm = TRUE), 4)
  ) %>% ungroup()

print(stats_summary)

# -------------------------
# 4. 可视化（改进）
# -------------------------
cat("生成图表...\n")

# 价格走势
p1 <- ggplot(stock_data_clean, aes(x = date, y = close, color = symbol)) +
  geom_line(size = 1) +
  labs(title = "各股票近一个月价格走势", x = "日期", y = "收盘价", color = "股票代码") +
  theme_minimal() + theme(plot.title = element_text(hjust = 0.5), legend.position = "bottom")

# 收益率分布：直方图 + 密度曲线，明确横纵轴标签
p2_improved <- ggplot(stock_data_clean, aes(x = daily_return * 100)) +
  geom_histogram(aes(y = ..density..), bins = 30, fill = "steelblue", alpha = 0.5, color = "black") +
  geom_density(color = "darkred", size = 1) +
  facet_wrap(~ symbol, scales = "free") +
  labs(title = "各股票日收益率分布（%）", x = "日收益率 (%)", y = "密度") +
  theme_minimal() + theme(plot.title = element_text(hjust = 0.5))

# 相关性热力图（补充轴标签）
returns_wide <- stock_data_clean %>%
  select(date, symbol, daily_return) %>%
  pivot_wider(names_from = symbol, values_from = daily_return) %>%
  select(-date)

cor_matrix <- cor(returns_wide, use = "complete.obs")
cor_df <- as.data.frame(as.table(cor_matrix)) %>%
  setNames(c("Stock1", "Stock2", "Correlation"))

p3 <- ggplot(cor_df, aes(x = Stock1, y = Stock2, fill = Correlation)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0, limits = c(-1, 1)) +
  labs(title = "股票收益率相关性热力图", x = "股票", y = "股票") +
  theme_minimal() + theme(plot.title = element_text(hjust = 0.5), axis.text.x = element_text(angle = 45, hjust = 1))

# 打印并保存基础图
print(p1)
print(p2_improved)
print(p3)

ggsave("股票价格走势.png", p1, width = 12, height = 8)
ggsave("收益率分布_improved.png", p2_improved, width = 12, height = 8)
ggsave("相关性热力图.png", p3, width = 10, height = 8)

# -------------------------
# 5. 预测：对数收益率 ARIMA + 蒙特卡洛模拟（fan chart）
# -------------------------
create_forecast_sim <- function(symbol_data, symbol_name, days_ahead = 7, n_sims = 500, probs = c(0.1, 0.25, 0.5, 0.75, 0.9)) {
  lr <- na.omit(symbol_data$log_return)
  if (length(lr) < 10) {
    cat("样本太少，跳过", symbol_name, "\n")
    return(NULL)
  }
  ts_lr <- ts(lr, frequency = 1)
  
  tryCatch({
    arima_model <- auto.arima(ts_lr)
    # 蒙特卡洛模拟：simulate.Arima
    sims_lr <- replicate(n_sims, as.numeric(simulate(arima_model, nsim = days_ahead)))
    # 累积对数收益率并还原价格路径
    last_price <- tail(symbol_data$close[!is.na(symbol_data$close)], 1)
    cum_lr <- apply(sims_lr, 2, cumsum) # days_ahead x n_sims
    price_paths <- apply(cum_lr, 2, function(x) last_price * exp(x)) # days_ahead x n_sims
    
    # 统计量：均值与分位数
    forecast_dates <- seq(max(symbol_data$date) + 1, by = "day", length.out = days_ahead)
    forecast_mean <- rowMeans(price_paths, na.rm = TRUE)
    forecast_q <- t(apply(price_paths, 1, function(x) quantile(x, probs = probs, na.rm = TRUE)))
    colnames(forecast_q) <- paste0("Q", probs*100)
    
    forecast_df <- data.frame(date = forecast_dates, mean = forecast_mean)
    forecast_df <- cbind(forecast_df, forecast_q)
    
    # 分位数带
    lower_10 <- forecast_df$Q10
    upper_90 <- forecast_df$Q90
    lower_25 <- forecast_df$Q25
    upper_75 <- forecast_df$Q75
    
    # 历史数据
    history_df <- symbol_data %>% select(date, close) %>% mutate(type = "历史数据")
    
    # 选择部分模拟路径用于绘图
    n_plot_sims <- min(plot_sims_to_show, n_sims)
    plot_paths_df <- data.frame(
      date = rep(forecast_dates, times = n_plot_sims),
      price = as.vector(price_paths[, 1:n_plot_sims]),
      sim = rep(1:n_plot_sims, each = days_ahead)
    )
    
    # fan chart 绘图
    p <- ggplot() +
      geom_line(data = history_df, aes(x = date, y = close), color = "black", size = 0.9) +
      geom_line(data = plot_paths_df, aes(x = date, y = price, group = sim), color = "grey70", alpha = 0.3) +
      geom_ribbon(aes(x = forecast_dates, ymin = lower_10, ymax = upper_90), fill = "red", alpha = 0.12) +
      geom_ribbon(aes(x = forecast_dates, ymin = lower_25, ymax = upper_75), fill = "red", alpha = 0.22) +
      geom_line(aes(x = forecast_dates, y = forecast_mean), color = "red", size = 1) +
      labs(title = paste(symbol_name, "- 价格预测（蒙特卡洛模拟）"), x = "日期", y = "价格") +
      theme_minimal() + theme(plot.title = element_text(hjust = 0.5))
    
    return(list(plot = p, forecast_table = forecast_df, price_paths = price_paths, model = arima_model))
  }, error = function(e) {
    cat("股票", symbol_name, "的预测失败:", e$message, "\n")
    return(NULL)
  })
}

# 执行预测并导出结果
forecast_results <- list()
for (sym in unique(stock_data_clean$symbol)) {
  cat("为", sym, "创建蒙特卡洛预测...\n")
  symbol_data <- stock_data_clean %>% filter(symbol == sym) %>% arrange(date)
  res <- create_forecast_sim(symbol_data, sym, days_ahead = forecast_horizon, n_sims = n_sims)
  if (!is.null(res)) {
    forecast_results[[sym]] <- res
    print(res$plot)
    
    # 导出预测表（均值与分位数）
    out_csv <- paste0(sym, "_forecast_table.csv")
    write.csv(res$forecast_table, out_csv, row.names = FALSE)
    out_xlsx <- paste0(sym, "_forecast_table.xlsx")
    write_xlsx(list(预测 = res$forecast_table), out_xlsx)
    
    # 导出所有模拟路径（列为 sim_1 ... sim_n）
    price_paths_df <- as.data.frame(res$price_paths)
    colnames(price_paths_df) <- paste0("sim_", seq_len(ncol(price_paths_df)))
    price_paths_df <- cbind(date = seq(max(symbol_data$date) + 1, by = "day", length.out = nrow(price_paths_df)), price_paths_df)
    write.csv(price_paths_df, paste0(sym, "_forecast_all_paths.csv"), row.names = FALSE)
    # 若需要 xlsx（注意文件可能较大）
    write_xlsx(list(所有路径 = price_paths_df), paste0(sym, "_forecast_all_paths.xlsx"))
  }
}

# -------------------------
# 6. 风险评估与保存
# -------------------------
risk_metrics <- stock_data_clean %>%
  group_by(symbol) %>%
  summarise(
    波动率 = sd(daily_return, na.rm = TRUE) * 100,
    最大单日跌幅 = min(daily_return, na.rm = TRUE) * 100,
    平均日收益率 = mean(daily_return, na.rm = TRUE) * 100,
    夏普比率 = mean(daily_return, na.rm = TRUE) / sd(daily_return, na.rm = TRUE),
    观测天数 = n()
  ) %>%
  arrange(desc(波动率))

print(risk_metrics)

# 保存统计与风险表
write.csv(stock_data_clean, "股票数据_clean.csv", row.names = FALSE)
write_xlsx(list(股票数据 = stock_data_clean), "股票数据_clean.xlsx")

write.csv(stats_summary, "基本统计.csv", row.names = FALSE)
write_xlsx(list(基本统计 = stats_summary), "基本统计.xlsx")

write.csv(risk_metrics, "风险评估.csv", row.names = FALSE)
write_xlsx(list(风险评估 = risk_metrics), "风险评估.xlsx")

# 保存预测图（每只股票）
for (sym in names(forecast_results)) {
  ggsave(paste0(sym, "_预测_fanchart.png"), forecast_results[[sym]]$plot, width = 10, height = 6)
}

cat("所有分析与导出完成，文件保存在当前工作目录。\n")
