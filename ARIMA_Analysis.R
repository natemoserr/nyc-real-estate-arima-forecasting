params <-
list(data_dir = ".")

knitr::opts_chunk$set(
  echo = TRUE, message = FALSE, warning = FALSE,
  fig.width = 7.5, fig.height = 3.5, fig.align = "center", out.width = "100%"
)
options(width = 80)  # keep printed R output inside the PDF page margins

packages <- c("tidyverse", "lubridate", "forecast", "tseries", "knitr")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  stop("Install these packages first: ", paste(missing, collapse = ", "))
}

library(tidyverse)
library(lubridate)
library(forecast)
library(tseries)
library(knitr)

# Find the folder that holds the four NYC tables. Knitting runs from the folder
# this .Rmd is saved in, so "." is that folder. It checks, in order:
#   1. params$data_dir (default ".", the .Rmd's own folder)
#   2. the .Rmd's own folder
#   3. any subfolder below it (for example NYC_RE/ or an unzipped NYC_RE/NYC_RE/)
required_files <- c("NYC_TRANSACTION_DATA.csv", "NEIGHBORHOOD.csv",
                    "BOROUGH.csv", "BUILDING_CLASS.csv")
subfolders <- dirname(list.files(".", pattern = "^NYC_TRANSACTION_DATA\\.csv$",
                                 recursive = TRUE, full.names = TRUE,
                                 ignore.case = TRUE))
candidates <- unique(c(params$data_dir, ".", subfolders))
has_files <- vapply(candidates,
                    function(p) all(file.exists(file.path(p, required_files))),
                    logical(1))
if (!any(has_files)) {
  stop("Could not find all four NYC CSV files (", paste(required_files, collapse = ", "),
       ") in the folder this report is saved in (", normalizePath("."),
       ") or any folder below it. Put the CSVs in that folder, or set params$data_dir.")
}
data_dir <- candidates[which(has_files)[1]]
message("Reading NYC data from: ", normalizePath(data_dir))

transactions   <- read_csv(file.path(data_dir, "NYC_TRANSACTION_DATA.csv"),
                           col_types = cols(SALE_DATE = col_character()),
                           show_col_types = FALSE)
neighborhoods  <- read_csv(file.path(data_dir, "NEIGHBORHOOD.csv"), show_col_types = FALSE)
boroughs       <- read_csv(file.path(data_dir, "BOROUGH.csv"), show_col_types = FALSE)
building_class <- read_csv(file.path(data_dir, "BUILDING_CLASS.csv"), show_col_types = FALSE)

# Join the tables so each sale carries its neighborhood, borough and building type
sales <- transactions %>%
  left_join(neighborhoods, by = "NEIGHBORHOOD_ID") %>%
  left_join(boroughs, by = "BOROUGH_ID") %>%
  left_join(building_class, by = c("BUILDING_CLASS_FINAL_ROLL" = "BUILDING_CODE_ID")) %>%
  mutate(
    SALE_DATE = as.Date(substr(SALE_DATE, 1, 10)),
    # Normalize names so "ST. ALBANS" and "ST ALBANS" match
    NBHD_KEY  = str_remove_all(str_to_upper(str_squish(NEIGHBORHOOD_NAME)), "[.]")
  )

# Study design shared by all three neighborhoods
start_date <- as.Date("2003-01-01")
test_start <- as.Date("2024-01-01")   # holdout: 2024 Q1 - 2025 Q4
end_date   <- as.Date("2026-01-01")   # data runs through 2025 Q4

neighborhood_list <- tribble(
  ~name,           ~borough,   ~key,
  "South Jamaica", "QUEENS",   "SOUTH JAMAICA",
  "East New York", "BROOKLYN", "EAST NEW YORK",
  "St. Albans",    "QUEENS",   "ST ALBANS"
)

arima_label <- function(fit) {
  o <- arimaorder(fit)
  lab <- sprintf("ARIMA(%d,%d,%d)", o[1], o[2], o[3])
  if (length(o) >= 6 && any(o[4:6] > 0)) {
    lab <- paste0(lab, sprintf("(%d,%d,%d)[%d]", o[4], o[5], o[6], o[7]))
  }
  if ("drift" %in% names(coef(fit))) lab <- paste(lab, "with drift")
  lab
}

analyze_neighborhood <- function(name, borough, key) {
  # 1. Filter to the neighborhood's residential sales
  raw <- sales %>%
    filter(BOROUGH_NAME == borough, NBHD_KEY == key, TYPE == "RESIDENTIAL",
           SALE_PRICE > 0, GROSS_SQUARE_FEET > 0, !is.na(SALE_DATE),
           SALE_DATE >= start_date, SALE_DATE < end_date)
  if (nrow(raw) == 0) stop("No residential sales found for ", name)

  # 2. Clean: size cap from training data only, then price floor
  gsf98 <- quantile(raw$GROSS_SQUARE_FEET[raw$SALE_DATE < test_start], 0.98, na.rm = TRUE)
  clean <- raw %>% filter(SALE_PRICE >= 10000, GROSS_SQUARE_FEET <= gsf98)

  # 3. Count sales per quarter; quarters with no sales count as zero
  quarterly <- clean %>%
    mutate(quarter_date = floor_date(SALE_DATE, "quarter")) %>%
    count(quarter_date, name = "volume") %>%
    complete(quarter_date = seq(start_date, as.Date("2025-10-01"), by = "quarter"),
             fill = list(volume = 0L)) %>%
    arrange(quarter_date)

  # 4. Train 2003-2023 (84 quarters), test 2024-2025 (8 quarters)
  ts_all <- ts(quarterly$volume, start = c(2003, 1), frequency = 4)
  train  <- window(ts_all, end = c(2023, 4))
  test   <- window(ts_all, start = c(2024, 1), end = c(2025, 4))

  # 5. Stationarity: ADF test and suggested differencing
  adf <- adf.test(train)
  d   <- ndiffs(train)
  D   <- nsdiffs(train)
  stationary <- train
  if (D > 0) stationary <- diff(stationary, lag = 4, differences = D)
  if (d > 0) stationary <- diff(stationary, differences = d)

  # 6. Model selection by AICc
  fit <- auto.arima(train, seasonal = TRUE, stepwise = FALSE, approximation = FALSE)

  # 7. Residual check (Ljung-Box); plots are drawn later
  invisible(capture.output(lb <- checkresiduals(fit, plot = FALSE)))

  # 8. Forecast the 8 test quarters with ARIMA and three benchmarks
  h <- length(test)
  fcs <- list(
    "ARIMA"          = forecast(fit, h = h),
    "ETS"            = forecast(ets(train, model = "ANN"), h = h),
    "Naive"          = naive(train, h = h),
    "Seasonal naive" = snaive(train, h = h)
  )
  acc <- bind_rows(lapply(names(fcs), function(m) {
    a <- accuracy(fcs[[m]], test)["Test set", c("RMSE", "MAE", "MAPE", "MASE")]
    tibble(Model = m, RMSE = a[["RMSE"]], MAE = a[["MAE"]],
           MAPE = a[["MAPE"]], MASE = a[["MASE"]])
  }))
  if (any(test == 0)) acc$MAPE <- NA_real_   # MAPE is undefined when an actual is zero

  # 9. Refit the chosen model on all 92 quarters and forecast 2026
  ord  <- arimaorder(fit)
  seas <- if (length(ord) >= 6) ord[4:6] else c(0, 0, 0)
  final_fit <- Arima(ts_all, order = ord[1:3],
                     seasonal = list(order = seas, period = 4),
                     include.mean  = "intercept" %in% names(coef(fit)),
                     include.drift = "drift" %in% names(coef(fit)))
  fc26 <- forecast(final_fit, h = 4, level = c(80, 95))

  list(name = name, borough = borough, n_sales = nrow(clean), gsf98 = gsf98,
       quarterly = quarterly, ts_all = ts_all, train = train, test = test,
       stationary = stationary, adf = adf, d = d, D = D, fit = fit, lb = lb,
       fcs = fcs, acc = acc, final_fit = final_fit, fc26 = fc26)
}

results <- pmap(neighborhood_list, analyze_neighborhood)
names(results) <- neighborhood_list$name

# One row per neighborhood; the text below pulls its numbers from this table
qlab <- function(d) paste0(year(d), " Q", quarter(d))

summary_tbl <- map_dfr(results, function(r) {
  arima_rmse <- r$acc$RMSE[r$acc$Model == "ARIMA"]
  best <- r$acc %>% slice_min(RMSE, n = 1, with_ties = FALSE)
  trn  <- r$quarterly %>% filter(quarter_date < test_start)
  peak <- trn %>% slice_max(volume, n = 1, with_ties = FALSE)
  low  <- trn %>% slice_min(volume, n = 1, with_ties = FALSE)
  tibble(
    neighborhood  = r$name,
    sales         = r$n_sales,
    model         = arima_label(r$fit),
    adf_p         = r$adf$p.value,
    d             = r$d,
    D             = r$D,
    aicc          = r$fit$aicc,
    lb_p          = r$lb$p.value,
    arima_rmse    = arima_rmse,
    arima_mase    = r$acc$MASE[r$acc$Model == "ARIMA"],
    best_model    = best$Model,
    best_rmse     = best$RMSE,
    gap_pct       = 100 * (arima_rmse / best$RMSE - 1),
    actual_2025   = sum(window(r$ts_all, start = c(2025, 1))),
    forecast_2026 = sum(r$fc26$mean),
    train_mean    = mean(trn$volume),
    test_mean     = mean(r$test),
    peak_q        = qlab(peak$quarter_date),
    peak_v        = peak$volume,
    low_q         = qlab(low$quarter_date),
    low_v         = low$volume,
    avg_2005      = mean(r$quarterly$volume[year(r$quarterly$quarter_date) == 2005]),
    avg_2010      = mean(r$quarterly$volume[year(r$quarterly$quarter_date) == 2010]),
    avg_2019      = mean(r$quarterly$volume[year(r$quarterly$quarter_date) == 2019]),
    last_train    = as.numeric(tail(r$train, 1)),
    covid_q2      = r$quarterly$volume[r$quarterly$quarter_date == as.Date("2020-04-01")],
    last_q        = tail(r$quarterly$volume, 1),
    arima_mae     = r$acc$MAE[r$acc$Model == "ARIMA"],
    lo80          = max(0, min(r$fc26$lower[, "80%"])),
    hi80          = max(r$fc26$upper[, "80%"]),
    change_pct    = 100 * (sum(r$fc26$mean) / sum(window(r$ts_all, start = c(2025, 1))) - 1),
    q_low         = min(r$fc26$mean),
    q_high        = max(r$fc26$mean),
    lo95          = max(0, min(r$fc26$lower[, "95%"])),
    hi95          = max(r$fc26$upper[, "95%"])
  )
})

val <- function(nb, col) summary_tbl[[col]][summary_tbl$neighborhood == nb]
fmt <- function(x, digits = 1) formatC(x, format = "f", digits = digits, big.mark = ",")
# "up 4.2%" / "down 10.1%" for year-over-year changes
chg <- function(x) paste0(if (x >= 0) "up " else "down ", fmt(abs(x)), "%")

history <- map_dfr(results, ~ mutate(.x$quarterly, neighborhood = .x$name))

ggplot(history, aes(quarter_date, volume)) +
  geom_line(color = "steelblue", linewidth = 0.7) +
  geom_vline(xintercept = test_start, linetype = "dashed") +
  facet_wrap(~ neighborhood, ncol = 1, scales = "free_y") +
  labs(title = "Quarterly residential sales, 2003-2025",
       subtitle = "Dashed line: start of the 2024-2025 test period",
       x = NULL, y = "Sales per quarter") +
  theme_minimal()

summary_tbl %>%
  transmute(Neighborhood = neighborhood, Sales = sales,
            `ADF p` = round(adf_p, 2), d, D, Model = model,
            AICc = round(aicc, 1), `Ljung-Box p` = round(lb_p, 2)) %>%
  kable(booktabs = TRUE,
        caption = "Stationarity tests, chosen model and residual check (training data, 2003-2023)")

for (r in results) {
  cat("\n=====", r$name, "=====\n")
  print(summary(r$fit))
}

for (r in results) {
  print(ggAcf(r$stationary) +
          labs(title = paste(r$name, "- ACF of the differenced training series")) +
          theme_minimal())
  print(ggPacf(r$stationary) +
          labs(title = paste(r$name, "- PACF of the differenced training series")) +
          theme_minimal())
}

for (r in results) checkresiduals(r$fit)

accuracy_all <- map_dfr(results, ~ mutate(.x$acc, Neighborhood = .x$name)) %>%
  relocate(Neighborhood) %>%
  group_by(Neighborhood) %>% arrange(RMSE, .by_group = TRUE) %>% ungroup()

accuracy_all %>%
  mutate(across(c(RMSE, MAE, MAPE, MASE), ~ round(.x, 2))) %>%
  kable(booktabs = TRUE, caption = "Test-period accuracy (8 quarters), best model first in each neighborhood")

holdout <- map_dfr(results, function(r) {
  tibble(Quarter = r$quarterly$quarter_date[r$quarterly$quarter_date >= test_start],
         Actual = as.numeric(r$test),
         !!!map(r$fcs, ~ as.numeric(.x$mean))) %>%
    mutate(neighborhood = r$name)
})

holdout %>%
  pivot_longer(-c(Quarter, neighborhood), names_to = "Series", values_to = "Sales") %>%
  ggplot(aes(Quarter, Sales, color = Series)) +
  geom_line() + geom_point(size = 1.5) +
  facet_wrap(~ neighborhood, ncol = 1, scales = "free_y") +
  labs(title = "Actual versus forecast sales in the test period", x = NULL,
       y = "Sales per quarter") +
  theme_minimal()

forecast_all <- map_dfr(results, function(r) {
  tibble(Neighborhood = r$name,
         Quarter  = paste0("2026 Q", 1:4),
         Forecast = as.numeric(r$fc26$mean),
         Lower80  = pmax(0, as.numeric(r$fc26$lower[, "80%"])),
         Upper80  = as.numeric(r$fc26$upper[, "80%"]),
         Lower95  = pmax(0, as.numeric(r$fc26$lower[, "95%"])),
         Upper95  = as.numeric(r$fc26$upper[, "95%"]))
})

forecast_all %>%
  mutate(across(where(is.numeric), ~ round(.x, 1))) %>%
  kable(booktabs = TRUE, caption = "2026 quarterly forecasts with 80% and 95% prediction intervals (lower bounds below zero shown as 0)")

summary_tbl %>%
  transmute(Neighborhood = neighborhood, `2025 actual` = actual_2025,
            `2026 forecast` = round(forecast_2026),
            `Change (%)` = round(100 * (forecast_2026 / actual_2025 - 1), 1)) %>%
  kable(booktabs = TRUE, caption = "Annual totals")

fc_plot <- map_dfr(results, function(r) {
  recent <- r$quarterly %>% filter(quarter_date >= as.Date("2020-01-01")) %>%
    transmute(Quarter = quarter_date, Sales = volume, type = "Actual")
  future <- tibble(Quarter = seq(as.Date("2026-01-01"), by = "quarter", length.out = 4),
                   Sales = as.numeric(r$fc26$mean), type = "Forecast",
                   lo80 = pmax(0, as.numeric(r$fc26$lower[, "80%"])),
                   hi80 = as.numeric(r$fc26$upper[, "80%"]),
                   lo95 = pmax(0, as.numeric(r$fc26$lower[, "95%"])),
                   hi95 = as.numeric(r$fc26$upper[, "95%"]))
  bind_rows(recent, future) %>% mutate(neighborhood = r$name)
})

ggplot(fc_plot, aes(Quarter, Sales)) +
  geom_ribbon(aes(ymin = lo95, ymax = hi95), fill = "darkorange", alpha = 0.15) +
  geom_ribbon(aes(ymin = lo80, ymax = hi80), fill = "darkorange", alpha = 0.30) +
  geom_line(aes(color = type)) + geom_point(aes(color = type), size = 1.2) +
  scale_color_manual(values = c(Actual = "steelblue", Forecast = "darkorange")) +
  facet_wrap(~ neighborhood, ncol = 1, scales = "free_y") +
  labs(title = "ARIMA forecast for 2026 (models refit on 2003-2025)",
       subtitle = "Shaded bands: 80% and 95% prediction intervals",
       x = NULL, y = "Sales per quarter", color = NULL) +
  theme_minimal()

sessionInfo()
