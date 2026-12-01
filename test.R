# Load required libraries
library(tidyverse)
library(vars)
library(urca)
library(tseries)
library(dplyr)
library(strucchange)

# Importing data
df <- read.csv("C:/Users/dell/Downloads/test/new_data.csv") %>%
  arrange(year) %>% 
  mutate(pb_diff = pb_ratio - lag(pb_ratio),
         debt_diff = ccd_debt_ratio - lag(ccd_debt_ratio)) 

df1 <- df %>%
  dplyr::select(year, pb_ratio, ccd_debt_ratio)

# Time series Obect
ts_data <- ts(df1[, c("pb_ratio", "ccd_debt_ratio")], start = 1988, frequency = 1)
ts_data

# ADF test
adf_pb <- ur.df(ts_data[,"pb_ratio"], type = "none", selectlags = "AIC")
summary(adf_pb)


adf_debt <- ur.df(ts_data[,"ccd_debt_ratio"], selectlags = "AIC", type = "none")
summary(adf_debt)

# Both series are non stationary. 
# For pb, tstat -2.88 > -4.15 so, failed to reject H0: pb ratio has a unit root (is non-stationary).
# For debt, tstat -1.9853 > -4.15 so, failed to reject H0: pb ratio has a unit root (is non-stationary).

# Differenced data
df_diff <- df %>%
  dplyr::select(year, pb_diff, debt_diff) %>%
  drop_na()
view(df_diff)

ts_diff <- ts(df_diff[, c("pb_diff", "debt_diff")], start = 1989, frequency = 1)
view(ts_diff)

# Stationarity test on first differenced data
adf_pb_diff <- ur.df(ts_diff[,"pb_diff"], type = "none", selectlags = "AIC")
summary(adf_pb_diff)

adf_debt_diff <- ur.df(ts_diff[,"debt_diff"], type = "none", selectlags = "AIC")
summary(adf_debt_diff)

kpss_test <- ur.kpss(ts_diff[,"debt_diff"])
summary(kpss_test)

# final data for VAR 
final_data <- df %>%
  dplyr::select(year, pb_ratio, debt_diff) %>%
  drop_na()
view(final_data)

# Time series object
final_ts <- ts(final_data[,c("pb_ratio", "debt_diff")], start = 1989, frequency = 1)
view(final_ts)

# VAR
model_var <- VAR(
  final_ts,
  p = 1,
  type = "const"
)
summary(model_var)


# Eigen value test
eigen_values <- roots(model_var)
print(eigen_values)
plot(model_var, names = "roots")

# eigen values are less than 1 so the system is dynamically stable.

# CUSUM test
cusum_df <- df %>%
  mutate(pb_lag = lag(pb_ratio),
         debt_lag = lag(debt_diff)) %>%
  dplyr::select(year, pb_ratio, debt_diff, pb_lag, debt_lag) %>%
  drop_na()

view(cusum_df)

# primary balance
cusum_pb <- efp(
  pb_ratio ~ pb_lag + debt_lag,
  data = cusum_df,
  type = "OLS-CUSUM"
)
sctest(cusum_pb)
plot(cusum_pb)

# Debt ratio
cusum_debt <- efp(
  debt_diff ~ pb_lag + debt_lag,
  data = cusum_df,
  type = "OLS-CUSUM"
)

sctest(cusum_debt)

# IRF
irf_debt <- irf(
  model_var,
  impulse = "pb_ratio",
  response = "debt_diff",
  n.ahead = 6,
  ortho = TRUE,
  cumulative = FALSE,
  boot = TRUE,
  runs = 2000,
  ci = 0.95
)
print(irf_debt)
plot(irf_debt)

irf_debt_cum <- irf(
  model_var,
  impulse = "pb_ratio",
  response = "debt_diff",
  n.ahead = 6,
  ortho = TRUE,
  cumulative = TRUE,
  boot = TRUE,
  runs = 2000,
  ci = 0.95
)
print(irf_debt_cum)
plot(irf_debt_cum)

irf_pb <- irf(
  model_var,
  impulse = "pb_ratio",
  response = "pb_ratio",
  n.ahead = 6,
  ortho = TRUE,
  cumulative = FALSE,
  boot = TRUE,
  runs = 5000,
  ci = 0.95
)

plot(irf_pb)

# Autocorreleation coefficients                                                                 
pb_df <- final_ts[, "pb_ratio"]
view(pb_df)

pb <- final_ts[, "pb_ratio"]      # same sample as your VAR (1989 onward)
n  <- length(pb)

max_lag <- min(10, floor(n / 3))  # paper uses 15 with 22-70 quarterly obs; annual data can't support that

ac_tab <- data.frame(
  lag    = 1:max_lag,
  AC     = round(acf(pb_df, lag.max = max_lag, plot = FALSE)$acf[-1], 4),
  Q      = round(sapply(1:max_lag, function(k) Box.test(pb, lag = k, type = "Ljung-Box")$statistic), 3),
  Prob_Q = round(sapply(1:max_lag, function(k) Box.test(pb, lag = k, type = "Ljung-Box")$p.value), 4)
)
ac_tab

acf(pb, lag.max = max_lag, main = "ACF of primary balance/GDP") 













