
# 0. PACHETE

library(forecast)
library(tseries)
library(urca)
library(FinTS)
library(lmtest)
library(fracdiff)
library(rugarch)
library(moments)
library(changepoint)
library(trend)
library(ggplot2)
library(dplyr)
library(tidyr)
library(lubridate)
library(readxl)
library(zoo)
library(vars)
library(tsDyn)

tema_licenta <- theme_minimal(base_size = 12, base_family = "serif") +
  theme(
    plot.title      = element_text(face = "bold", size = 13, hjust = 0.5),
    plot.subtitle   = element_text(size = 10, hjust = 0.5, color = "grey40"),
    axis.title      = element_text(size = 11),
    axis.text       = element_text(size = 10),
    panel.grid.major = element_line(color = "grey90", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    panel.border    = element_rect(color = "grey70", fill = NA, linewidth = 0.5),
    legend.position = "bottom",
    legend.title    = element_text(size = 10),
    legend.text     = element_text(size = 9)
  )

# 1. ANALIZA UNIVARIATĂ XOM

# 1.1 Citire și prelucrare date XOM
xom_raw <- read.csv(
  "C:/Users/user/OneDrive/Desktop/LICENTAAA/XOM.csv",
  sep = ";", header = TRUE
)

xom <- xom_raw %>%
  rename(Date = 1, Price = 2) %>%
  mutate(
    Date  = as.Date(Date, format = "%m/%d/%Y"),
    Price = as.numeric(Price)
  ) %>%
  arrange(Date) %>%
  filter(!is.na(Date), !is.na(Price)) %>%
  mutate(
    log_price  = log(Price),
    return_pct = (log_price - lag(log_price)) * 100
  ) %>%
  drop_na()

price_ts <- ts(xom$Price,      frequency = 252)
r_ts     <- ts(xom$return_pct, frequency = 252)
ret_vals <- as.numeric(r_ts)

cat(sprintf("Observații după calculul rentabilităților: %d\n", nrow(xom)))

# 1.2 Grafic prețuri XOM
ggplot(xom, aes(x = Date, y = Price)) +
  geom_line(color = "#1B3A6B", linewidth = 0.7) +
  annotate("rect",
           xmin = as.Date("2018-10-01"), xmax = as.Date("2018-12-31"),
           ymin = -Inf, ymax = Inf, fill = "#8B7355", alpha = 0.08) +
  annotate("text", x = as.Date("2018-11-15"), y = max(xom$Price) * 0.52,
           label = "Război\nSUA–China", color = "#8B7355", size = 2.6, hjust = 0.5) +
  annotate("rect",
           xmin = as.Date("2020-02-01"), xmax = as.Date("2020-06-01"),
           ymin = -Inf, ymax = Inf, fill = "#8B1A1A", alpha = 0.10) +
  annotate("text", x = as.Date("2020-04-01"), y = max(xom$Price) * 0.95,
           label = "COVID-19", color = "#8B1A1A", size = 2.8, hjust = 0.5) +
  annotate("rect",
           xmin = as.Date("2022-01-01"), xmax = as.Date("2022-12-31"),
           ymin = -Inf, ymax = Inf, fill = "#C17A2A", alpha = 0.10) +
  annotate("text", x = as.Date("2022-07-01"), y = max(xom$Price) * 0.85,
           label = "Criza\nenergetică\n(Ucraina)", color = "#C17A2A", size = 2.8, hjust = 0.5) +
  annotate("rect",
           xmin = as.Date("2026-02-28"), xmax = as.Date("2026-05-01"),
           ymin = -Inf, ymax = Inf, fill = "#7A3B69", alpha = 0.10) +
  annotate("text", x = as.Date("2026-03-20"), y = max(xom$Price) * 0.88,
           label = "SUA–Iran\nHormuz", color = "#7A3B69", size = 2.6, hjust = 0.5) +
  labs(
    title    = "Evoluția prețului acțiunii XOM — ExxonMobil (2016–2026)",
    subtitle = "Prețuri zilnice de închidere (USD) | NYSE",
    x = "Data", y = "Preț (USD)"
  ) +
  tema_licenta

# 1.3 Grafic rentabilități XOM
ggplot(xom, aes(x = Date, y = return_pct)) +
  geom_line(color = "#1B3A6B", linewidth = 0.4, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "#C0392B", linetype = "dashed", linewidth = 0.6) +
  geom_hline(yintercept = c(-3, 3), color = "#E67E22", linetype = "dotted", linewidth = 0.5) +
  labs(
    title    = "Rentabilități logaritmice zilnice XOM (2016–2026)",
    subtitle = "r_t = [ln(P_t) − ln(P_{t−1})] × 100",
    x = "Data", y = "Rentabilitate (%)"
  ) +
  tema_licenta

# 1.4 Statistici descriptive XOM
cat(sprintf("Număr observații:        %d\n",       length(ret_vals)))
cat(sprintf("Perioada:                %s – %s\n",
            as.character(min(xom$Date)), as.character(max(xom$Date))))
cat(sprintf("Media:                   %.6f %%\n",  mean(ret_vals)))
cat(sprintf("Mediana:                 %.6f %%\n",  median(ret_vals)))
cat(sprintf("Deviație standard:       %.6f %%\n",  sd(ret_vals)))
cat(sprintf("Volatilitate anualizată: %.4f %%\n",  sd(ret_vals) * sqrt(252)))
cat(sprintf("Minim:                   %.4f %%\n",  min(ret_vals)))
cat(sprintf("Maxim:                   %.4f %%\n",  max(ret_vals)))
cat(sprintf("Skewness:                %.6f\n",     skewness(ret_vals)))
cat(sprintf("Kurtosis excesiv:        %.6f\n",     kurtosis(ret_vals) - 3))

# 1.5 Test Jarque-Bera
jarque.bera.test(ret_vals)

# 1.6 Histogramă XOM
ggplot(xom, aes(x = return_pct)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 80, fill = "#1B3A6B", alpha = 0.75,
                 color = "white", linewidth = 0.2) +
  stat_function(fun = dnorm,
                args = list(mean = mean(ret_vals), sd = sd(ret_vals)),
                color = "#8B1A1A", linewidth = 1.5, linetype = "dashed") +
  geom_density(color = "#e8a838", linewidth = 1.2) +
  labs(
    title    = "Distribuția rentabilităților XOM vs. Distribuția Normală",
    subtitle = "Portocaliu = densitate empirică | Roșu = normală teoretică",
    x = "Rentabilitate (%)", y = "Densitate"
  ) +
  tema_licenta

# 1.7 QQ-plot XOM
qqnorm(ret_vals,
       main = "QQ Plot — Rentabilități XOM vs. Normală",
       col = "#1b2a6b", pch = 16, cex = 0.4)
qqline(ret_vals, col = "#8b1a1a", lwd = 2)

# 1.8 Teste Ljung-Box
cat("\nTest Ljung-Box pe rentabilități:\n")
for (lag in c(1, 5, 10, 20)) {
  lb <- Box.test(ret_vals, lag = lag, type = "Ljung-Box")
  cat(sprintf("Lag %2d: Q = %8.4f, p = %.4f  %s\n",
              lag, lb$statistic, lb$p.value,
              ifelse(lb$p.value < 0.05, "[*]", "[NS]")))
}

# 1.9 Test ARCH-LM
ArchTest(ret_vals, lags = 5)
ArchTest(ret_vals, lags = 12)

# 1.10 Corelograme ACF/PACF
par(mfrow = c(3, 2), mar = c(4, 4, 3, 1))
Acf(ret_vals,       lag.max = 40, main = "ACF — Rentabilități XOM",      col = "#1B3A6B", lwd = 2)
Pacf(ret_vals,      lag.max = 40, main = "PACF — Rentabilități XOM",     col = "#1B3A6B", lwd = 2)
Acf(ret_vals^2,     lag.max = 40, main = "ACF — Pătrate rentabilități",  col = "#C17A2A", lwd = 2)
Pacf(ret_vals^2,    lag.max = 40, main = "PACF — Pătrate rentabilități", col = "#C17A2A", lwd = 2)
Acf(abs(ret_vals),  lag.max = 40, main = "ACF — |Rentabilități|",        col = "#4A7C59", lwd = 2)
Pacf(abs(ret_vals), lag.max = 40, main = "PACF — |Rentabilități|",       col = "#4A7C59", lwd = 2)
par(mfrow = c(1, 1))

# 2. STAȚIONARITATE XOM

cat("\n--- ADF pe prețuri XOM ---\n")
summary(ur.df(price_ts, type = "drift", selectlags = "AIC"))

cat("\n--- ADF pe rentabilități XOM (drift) ---\n")
summary(ur.df(r_ts, type = "drift", selectlags = "AIC"))

cat("\n--- ADF pe rentabilități XOM (none) ---\n")
summary(ur.df(r_ts, type = "none", selectlags = "AIC"))

cat("\n--- KPSS pe rentabilități XOM ---\n")
summary(ur.kpss(r_ts, type = "mu", lags = "short"))

cat("\n--- Phillips-Perron XOM ---\n")
pp.test(as.numeric(price_ts))
pp.test(as.numeric(r_ts))

cat("\n--- ndiffs XOM ---\n")
cat("ndiffs (KPSS):", ndiffs(r_ts, test = "kpss"), "\n")
cat("ndiffs (ADF): ", ndiffs(r_ts, test = "adf"),  "\n")
cat("ndiffs (PP):  ", ndiffs(r_ts, test = "pp"),   "\n")

# 3. ANALIZA STRUCTURALĂ XOM

# 3.1 Teste de trend
cat("\n--- Mann-Kendall XOM ---\n")
print(mk.test(as.numeric(price_ts)))
print(mk.test(as.numeric(r_ts)))

cat("\n--- Cox-Stuart XOM ---\n")
cs.test(as.numeric(price_ts))
cs.test(as.numeric(r_ts))

# 3.2 Descompunere STL
stl_result <- stl(price_ts, s.window = "periodic", robust = TRUE)
plot(stl_result, main = "Descompunere STL — Prețuri XOM")

# 3.3 Volatilitate anualizată pe ani
xom <- xom %>% mutate(an = year(Date))
xom %>%
  group_by(an) %>%
  summarise(Vol_anuala = round(sd(return_pct, na.rm = TRUE) * sqrt(252), 2)) %>%
  print()

# 3.4 Changepoints în varianță
cp_var <- cpt.var(as.numeric(r_ts), method = "PELT", penalty = "BIC")
cat("Număr changepoints detectate:", ncpts(cp_var), "\n")
if (ncpts(cp_var) > 0) {
  cat("Date calendaristice:\n")
  print(xom$Date[cpts(cp_var)])
}
plot(cp_var,
     main  = "Changepoints în Varianță — Rentabilități XOM",
     xlab  = "Observație", ylab = "Rentabilitate (%)",
     cpt.col = "#8B1A1A", cpt.width = 1.8)

# 3.5 Analiză pe subperioade
subperioade <- list(
  "Pre-COVID (2016-2019)"   = xom %>% filter(Date < as.Date("2020-02-01")),
  "COVID-19 (2020)"         = xom %>% filter(Date >= as.Date("2020-02-01") & Date <= as.Date("2020-12-31")),
  "Redresare (2021)"        = xom %>% filter(Date > as.Date("2020-12-31") & Date <= as.Date("2021-12-31")),
  "Criză energetică (2022)" = xom %>% filter(Date >= as.Date("2022-01-01") & Date <= as.Date("2022-12-31")),
  "Normalizare (2023-2026)" = xom %>% filter(Date > as.Date("2022-12-31"))
)

cat("\n=== STATISTICI PE SUBPERIOADE XOM ===\n")
for (nume in names(subperioade)) {
  r <- subperioade[[nume]]$return_pct
  cat(sprintf("\n%s:\n", nume))
  cat(sprintf("  N obs:       %d\n",    length(r)))
  cat(sprintf("  Media:       %.4f%%\n", mean(r, na.rm = TRUE)))
  cat(sprintf("  Vol anuală:  %.4f%%\n", sd(r, na.rm = TRUE) * sqrt(252)))
  cat(sprintf("  Skewness:    %.4f\n",   skewness(r, na.rm = TRUE)))
  cat(sprintf("  Kurtosis exc:%.4f\n",   kurtosis(r, na.rm = TRUE) - 3))
}

# 4. DELIMITARE TRAINING / TEST XOM

N       <- length(r_ts)
N_TRAIN <- floor(0.80 * N)
H       <- 30

training <- window(r_ts, end   = time(r_ts)[N_TRAIN])
test     <- window(r_ts, start = time(r_ts)[N_TRAIN + 1])

cat(sprintf("Total observații: %d\n", N))
cat(sprintf("Training:         %d obs (%.1f%%)\n", length(training), length(training)/N*100))
cat(sprintf("Test:             %d obs (%.1f%%)\n", length(test),     length(test)/N*100))
cat(sprintf("Data split:       %s\n", as.character(xom$Date[N_TRAIN])))

# 5. MODELE ARIMA XOM

cat("\n--- auto.arima XOM ---\n")
fit_auto <- auto.arima(
  training,
  seasonal = FALSE, stepwise = FALSE, approximation = FALSE,
  max.p = 5, max.q = 5
)
summary(fit_auto)
coeftest(fit_auto)

# Modele candidate
fit_wn     <- Arima(training, order = c(0,0,0), include.mean = TRUE)
fit_ar1    <- Arima(training, order = c(1,0,0), include.mean = TRUE)
fit_ma1    <- Arima(training, order = c(0,0,1), include.mean = TRUE)
fit_arma11 <- Arima(training, order = c(1,0,1), include.mean = TRUE)
fit_ar2    <- Arima(training, order = c(2,0,0), include.mean = TRUE)

tabel_modele <- data.frame(
  Model = c("WN(0,0,0)", "AR(1)", "MA(1)", "ARMA(1,1)", "AR(2)", "auto.arima"),
  AIC   = c(AIC(fit_wn), AIC(fit_ar1), AIC(fit_ma1), AIC(fit_arma11), AIC(fit_ar2), AIC(fit_auto)),
  BIC   = c(BIC(fit_wn), BIC(fit_ar1), BIC(fit_ma1), BIC(fit_arma11), BIC(fit_ar2), BIC(fit_auto))
) %>% arrange(AIC)
print(tabel_modele)

best_arima <- fit_auto

# Diagnosticul reziduurilor ARIMA
res_arima <- residuals(best_arima)
cat("\n--- Ljung-Box pe reziduuri ARIMA ---\n")
for (lag in c(5, 10, 20)) {
  lb <- Box.test(res_arima, lag = lag, type = "Ljung-Box")
  cat(sprintf("Lag %2d: Q = %7.4f, p = %.4f  %s\n",
              lag, lb$statistic, lb$p.value,
              ifelse(lb$p.value > 0.05, "[OK]", "[*Autocorelare]")))
}
ArchTest(res_arima, lags = 5)
ArchTest(res_arima, lags = 12)

# 6. MODEL ARFIMA XOM

fit_arfima <- arfima(training)
print(fit_arfima)

cat("\n--- Comparație AIC: ARIMA vs ARFIMA ---\n")
cat("AIC ARIMA:  ", AIC(best_arima), "\n")
cat("AIC ARFIMA: ", AIC(fit_arfima), "\n")

# 7. MODELE GARCH XOM

# Test ARCH-LM formal pe training
cat("\n--- ARCH-LM pe training XOM ---\n")
for (lag in c(1, 5, 10, 20)) {
  at <- ArchTest(as.numeric(training), lags = lag)
  cat(sprintf("Lag %2d: Chi²=%.2f, p=%.6f  %s\n",
              lag, at$statistic, at$p.value,
              ifelse(at$p.value < 0.01, "[*** ARCH]", "[NS]")))
}

# sGARCH(1,1)
spec_garch11 <- ugarchspec(
  variance.model     = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std"
)
fit_garch11 <- ugarchfit(spec = spec_garch11, data = as.numeric(training))
show(fit_garch11)

# eGARCH(1,1)
spec_egarch <- ugarchspec(
  variance.model     = list(model = "eGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std"
)
fit_egarch <- ugarchfit(spec = spec_egarch, data = as.numeric(training))
show(fit_egarch)

# GJR-GARCH(1,1)
spec_gjr <- ugarchspec(
  variance.model     = list(model = "gjrGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std"
)
fit_gjr <- ugarchfit(spec = spec_gjr, data = as.numeric(training))
show(fit_gjr)

# Sign Bias Test
signbias(fit_garch11)

# Comparație AIC/BIC
ic_garch <- infocriteria(fit_garch11)
ic_egarch <- infocriteria(fit_egarch)
ic_gjr    <- infocriteria(fit_gjr)

tabel_garch <- data.frame(
  Model = c("sGARCH(1,1)", "eGARCH(1,1)", "GJR-GARCH(1,1)"),
  AIC   = c(ic_garch["Akaike",],  ic_egarch["Akaike",],  ic_gjr["Akaike",]),
  BIC   = c(ic_garch["Bayes",],   ic_egarch["Bayes",],   ic_gjr["Bayes",])
) %>% arrange(AIC)
print(tabel_garch)

fit_best_garch <- fit_egarch

# Diagnosticul reziduurilor eGARCH
res_std <- residuals(fit_best_garch, standardize = TRUE)
Box.test(res_std,   lag = 10, type = "Ljung-Box")
Box.test(res_std^2, lag = 10, type = "Ljung-Box")
ArchTest(as.numeric(res_std), lags = 10)
jarque.bera.test(as.numeric(res_std))

# Grafic volatilitate condiționată
sigma_hist <- sigma(fit_best_garch)
vol_data   <- data.frame(
  Date  = xom$Date[1:length(sigma_hist)],
  Sigma = as.numeric(sigma_hist) * sqrt(252)
)
ggplot(vol_data, aes(x = Date, y = Sigma)) +
  geom_line(color = "#1B3A6B", linewidth = 0.5) +
  geom_area(fill = "#1B3A6B", alpha = 0.08) +
  labs(
    title    = "Volatilitate condiționată eGARCH(1,1) — XOM (anualizată)",
    subtitle = expression(sigma[t] %*% sqrt(252)),
    x = "Data", y = "Volatilitate anualizată (%)"
  ) +
  tema_licenta

# News Impact Curve
ni_garch  <- newsimpact(fit_garch11)
ni_egarch <- newsimpact(fit_egarch)

ni_df <- data.frame(
  zx    = c(ni_garch$zx, ni_egarch$zx),
  zy    = c(ni_garch$zy, ni_egarch$zy),
  model = rep(c("sGARCH(1,1) — Simetrică", "eGARCH(1,1) — Efect levier"),
              each = length(ni_garch$zx))
)
ggplot(ni_df, aes(x = zx, y = zy, color = model)) +
  geom_line(linewidth = 1.1) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#555555", linewidth = 0.5) +
  scale_color_manual(values = c(
    "sGARCH(1,1) — Simetrică"    = "#8b1a1a",
    "eGARCH(1,1) — Efect levier" = "#1B3A6B"
  )) +
  facet_wrap(~model, scales = "free_y") +
  labs(
    title    = "News Impact Curve — sGARCH vs. eGARCH (XOM)",
    subtitle = "Asimetria eGARCH confirmă efectul de levier",
    x = "Șoc (z_t)", y = expression(sigma[t+1]^2)
  ) +
  tema_licenta +
  theme(legend.position = "none")

# 8. VALUE AT RISK DINAMIC XOM

shape_param <- coef(fit_best_garch)["shape"]
mu_est      <- coef(fit_best_garch)["mu"]
q95 <- qt(0.05, df = shape_param) / sqrt(shape_param / (shape_param - 2))
q99 <- qt(0.01, df = shape_param) / sqrt(shape_param / (shape_param - 2))

sigma_full <- sigma(fit_best_garch)
VaR_95 <- as.numeric(mu_est) + q95 * as.numeric(sigma_full)
VaR_99 <- as.numeric(mu_est) + q99 * as.numeric(sigma_full)

# Grafic VaR dinamic
var_data <- data.frame(
  Date   = xom$Date[1:length(VaR_95)],
  ret    = as.numeric(training),
  VaR_95 = VaR_95,
  VaR_99 = VaR_99
)
ggplot(var_data, aes(x = Date)) +
  geom_line(aes(y = ret),    color = "#1B3A6B", linewidth = 0.4, alpha = 0.7) +
  geom_line(aes(y = VaR_95), color = "#C17A2A", linewidth = 0.9) +
  geom_line(aes(y = VaR_99), color = "#8B1A1A", linewidth = 0.8, linetype = "dashed") +
  labs(
    title    = "VaR Dinamic eGARCH(1,1) — XOM",
    subtitle = "Portocaliu = VaR 95% | Roșu = VaR 99% | Albastru = rentabilități",
    x = "Data", y = "Rentabilitate / VaR (%)"
  ) +
  tema_licenta

# Backtesting VaR
exceedances_95 <- sum(as.numeric(training) < VaR_95)
exceedances_99 <- sum(as.numeric(training) < VaR_99)
n_train        <- length(training)

cat(sprintf("\nBacktesting VaR XOM:\n"))
cat(sprintf("VaR 95%%: %d din %d (%.2f%% vs 5.00%%)\n",
            exceedances_95, n_train, exceedances_95/n_train*100))
cat(sprintf("VaR 99%%: %d din %d (%.2f%% vs 1.00%%)\n",
            exceedances_99, n_train, exceedances_99/n_train*100))

# Excedențe pe ani
breach_data <- var_data %>%
  mutate(breach_95 = ret < VaR_95, breach_99 = ret < VaR_99, an = format(Date, "%Y"))

breach_annual <- breach_data %>%
  group_by(an) %>%
  summarise(excedente_95 = sum(breach_95), excedente_99 = sum(breach_99)) %>%
  pivot_longer(cols = c(excedente_95, excedente_99), names_to = "nivel", values_to = "n")

ggplot(breach_annual, aes(x = an, y = n, fill = nivel)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("excedente_95" = "#C17A2A", "excedente_99" = "#8B1A1A"),
                    labels = c("VaR 95%", "VaR 99%")) +
  labs(title = "Excedențe VaR pe ani — XOM", x = "An", y = "Număr excedențe", fill = "Nivel VaR") +
  tema_licenta

# 9. PROGNOZE XOM

# Reestimare pe seria completă
fit_final_arima <- auto.arima(r_ts, seasonal = FALSE, stepwise = FALSE, approximation = FALSE)

spec_final_garch <- ugarchspec(
  variance.model     = list(model = "eGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std"
)
fit_final_garch <- ugarchfit(spec = spec_final_garch, data = as.numeric(r_ts))

fc_arima_final <- forecast(fit_final_arima, h = H)
fc_garch_final <- ugarchforecast(fit_final_garch, n.ahead = H)

# Grafic prognoze rentabilități
autoplot(fc_arima_final) +
  ggtitle(sprintf("Prognoză ARIMA — Rentabilități XOM (h=%d zile)", H)) +
  xlab("Timp") + ylab("Rentabilitate (%)") +
  tema_licenta

# Grafic prognoze volatilitate
sigma_df <- data.frame(
  Ziua   = 1:H,
  SigmaA = as.numeric(sigma(fc_garch_final)) * sqrt(252)
)
ggplot(sigma_df, aes(x = Ziua, y = SigmaA)) +
  geom_line(color = "#1B3A6B", linewidth = 1.1) +
  geom_point(color = "#1B3A6B", size = 1.8) +
  labs(
    title    = sprintf("Prognoză volatilitate eGARCH(1,1) — XOM (h=%d zile, anualizat)", H),
    subtitle = expression(sigma[t] %*% sqrt(252)),
    x = "Zile bursiere", y = "Volatilitate anualizată prognozată (%)"
  ) +
  tema_licenta

# Reconstrucție prețuri prognozate
last_price   <- tail(xom$Price, 1)
fc_ret_dec   <- as.numeric(fc_arima_final$mean) / 100
fc_ret_lower <- fc_arima_final$lower[, 2] / 100
fc_ret_upper <- fc_arima_final$upper[, 2] / 100

fc_price_point <- last_price * exp(cumsum(fc_ret_dec))
fc_price_lower <- last_price * exp(cumsum(fc_ret_lower))
fc_price_upper <- last_price * exp(cumsum(fc_ret_upper))

prognoza_df <- data.frame(
  Ziua           = 1:H,
  Pret_prognozat = round(fc_price_point, 2),
  IC95_lower     = round(fc_price_lower, 2),
  IC95_upper     = round(fc_price_upper, 2),
  Sigma_zilnica  = round(as.numeric(sigma(fc_garch_final)), 4)
)
cat("\nTabel prognoze prețuri XOM:\n")
print(head(prognoza_df, 20))

# Grafic prețuri observate + prognoze
prices_recent <- tail(xom$Price, 90)
dates_recent  <- tail(xom$Date,  90)
dates_fc <- seq(max(xom$Date) + 1, by = "day", length.out = H * 2)[
  !weekdays(seq(max(xom$Date) + 1, by = "day", length.out = H * 2)) %in% c("Saturday", "Sunday")
][1:H]

ggplot() +
  geom_ribbon(
    data = data.frame(Date = dates_fc, lo = fc_price_lower, hi = fc_price_upper),
    aes(x = Date, ymin = lo, ymax = hi), fill = "#1B3A6B", alpha = 0.12
  ) +
  geom_line(data = data.frame(Date = dates_recent, Price = prices_recent),
            aes(x = Date, y = Price), color = "#1B3A6B", linewidth = 0.8) +
  geom_line(data = data.frame(Date = dates_fc, Price = fc_price_point),
            aes(x = Date, y = Price), color = "#8B1A1A", linewidth = 0.7) +
  geom_vline(xintercept = as.numeric(max(xom$Date)),
             linetype = "dashed", color = "#555555", linewidth = 0.6) +
  labs(
    title    = sprintf("XOM — Ultimele 90 zile + Prognoză %d zile bursiere", H),
    subtitle = "Roșu = Prognoză centrală | Albastru = Interval de încredere 95%",
    x = "Data", y = "Preț (USD)"
  ) +
  tema_licenta

# 10. EVALUAREA PERFORMANȚEI XOM

fc_arima_test <- forecast(best_arima, h = length(test))
fit_ets       <- ets(training)
fc_ets_test   <- forecast(fit_ets, h = length(test))
fc_garch_test <- ugarchforecast(fit_best_garch, n.ahead = length(test))
garch_mean_ts <- ts(as.numeric(fitted(fc_garch_test)),
                    start = start(test), frequency = frequency(test))

acc_arima <- accuracy(fc_arima_test, test)
acc_ets   <- accuracy(fc_ets_test,   test)
err_garch <- as.numeric(test) - as.numeric(garch_mean_ts)

cat("\n--- Acuratețe ARIMA (test set) ---\n")
print(acc_arima["Test set", c("ME", "RMSE", "MAE")])
cat("\n--- Acuratețe ETS (test set) ---\n")
print(acc_ets["Test set",   c("ME", "RMSE", "MAE")])
cat("\n--- Acuratețe GARCH medie (test set) ---\n")
cat(sprintf("ME:   %.6f\nRMSE: %.6f\nMAE:  %.6f\n",
            mean(err_garch), sqrt(mean(err_garch^2)), mean(abs(err_garch))))

# Test Diebold-Mariano
err_arima <- as.numeric(test) - as.numeric(fc_arima_test$mean)
err_ets   <- as.numeric(test) - as.numeric(fc_ets_test$mean)
cat("\n--- Diebold-Mariano: ARIMA vs ETS ---\n")
dm.test(err_arima, err_ets, h = 1)
cat("\n--- Diebold-Mariano: ARIMA vs GARCH ---\n")
dm.test(err_arima, err_garch, h = 1)

# PARTEA 2 — ANALIZA UNIVARIATĂ OMV PETROM (SNP)

# 2.1 Citire și prelucrare date SNP
omv_raw <- read_excel("C:/Users/user/OneDrive/Desktop/LICENTAAA/OMV.xls")

omv <- omv_raw %>%
  rename(Date = 1, Price = 2) %>%
  mutate(
    Date  = as.Date(Date, format = "%m/%d/%Y"),
    Price = as.numeric(Price)
  ) %>%
  arrange(Date) %>%
  filter(!is.na(Date), !is.na(Price)) %>%
  mutate(
    log_price  = log(Price),
    return_pct = (log_price - lag(log_price)) * 100
  ) %>%
  drop_na()

price_ts_snp <- ts(omv$Price,      frequency = 252)
r_ts_snp     <- ts(omv$return_pct, frequency = 252)
ret_vals_snp <- as.numeric(r_ts_snp)

cat(sprintf("\n=== DATE OMV PETROM ===\n"))
cat(sprintf("Observații:      %d\n",    nrow(omv)))
cat(sprintf("Perioada:        %s – %s\n", as.character(min(omv$Date)), as.character(max(omv$Date))))
cat(sprintf("Zile return=0:   %d (%.2f%%)\n",
            sum(ret_vals_snp == 0), sum(ret_vals_snp == 0)/length(ret_vals_snp)*100))

# 2.2 Grafic prețuri SNP
ggplot(omv, aes(x = Date, y = Price)) +
  geom_line(color = "darkgreen", linewidth = 0.7) +
  annotate("rect",
           xmin = as.Date("2020-02-01"), xmax = as.Date("2020-06-01"),
           ymin = -Inf, ymax = Inf, fill = "red", alpha = 0.12) +
  annotate("text", x = as.Date("2020-04-01"), y = max(omv$Price) * 0.95,
           label = "COVID-19\n(−49%)", color = "red3", size = 3) +
  annotate("rect",
           xmin = as.Date("2022-01-01"), xmax = as.Date("2022-12-31"),
           ymin = -Inf, ymax = Inf, fill = "orange", alpha = 0.12) +
  annotate("text", x = as.Date("2022-07-01"), y = max(omv$Price) * 0.80,
           label = "Criză\nenergetică\n(record 1,07 RON)", color = "darkorange", size = 3) +
  labs(
    title    = "Evoluția prețului acțiunii SNP — OMV Petrom (2016–2026)",
    subtitle = "Prețuri zilnice de închidere (RON) | BVB",
    x = "Data", y = "Preț (RON)"
  ) +
  tema_licenta

# 2.3 Grafic rentabilități SNP
ggplot(omv, aes(x = Date, y = return_pct)) +
  geom_line(color = "darkgreen", linewidth = 0.4, alpha = 0.85) +
  geom_hline(yintercept = 0, color = "red3", linetype = "dashed", linewidth = 0.7) +
  geom_hline(yintercept = c(-3, 3), color = "orange", linetype = "dotted", linewidth = 0.5) +
  annotate("point", x = as.Date("2020-03-09"), y = -14.9106, color = "red", size = 3) +
  annotate("text",  x = as.Date("2020-03-09"), y = -13.5,
           label = "−14,91%\n(9 mar. 2020)", color = "red3", size = 2.8) +
  labs(
    title    = "Rentabilități logaritmice zilnice SNP — OMV Petrom (2016–2026)",
    subtitle = "r_t = [ln(P_t) − ln(P_{t−1})] × 100 | RON",
    x = "Data", y = "Rentabilitate (%)"
  ) +
  tema_licenta

# 2.4 Statistici descriptive SNP
cat(sprintf("\nMedia:                   %.6f %%\n",  mean(ret_vals_snp)))
cat(sprintf("Mediana:                 %.6f %%\n",  median(ret_vals_snp)))
cat(sprintf("Deviație standard:       %.6f %%\n",  sd(ret_vals_snp)))
cat(sprintf("Volatilitate anualizată: %.4f %%\n",  sd(ret_vals_snp) * sqrt(252)))
cat(sprintf("Minim:                   %.4f %%\n",  min(ret_vals_snp)))
cat(sprintf("Maxim:                   %.4f %%\n",  max(ret_vals_snp)))
cat(sprintf("Skewness:                %.6f\n",     skewness(ret_vals_snp)))
cat(sprintf("Kurtosis excesiv:        %.6f\n",     kurtosis(ret_vals_snp) - 3))
jarque.bera.test(ret_vals_snp)

# 2.5 Teste Ljung-Box și ARCH-LM SNP
cat("\nTest Ljung-Box pe rentabilități SNP:\n")
for (lag in c(1, 5, 10, 20)) {
  lb <- Box.test(ret_vals_snp, lag = lag, type = "Ljung-Box")
  cat(sprintf("Lag %2d: Q = %8.4f, p = %.4f  %s\n",
              lag, lb$statistic, lb$p.value,
              ifelse(lb$p.value < 0.05, "[*]", "[NS]")))
}
ArchTest(ret_vals_snp, lags = 5)
ArchTest(ret_vals_snp, lags = 12)

# 2.6 Staționaritate SNP
cat("\n--- ADF pe prețuri SNP ---\n")
summary(ur.df(price_ts_snp, type = "drift", selectlags = "AIC"))
cat("\n--- ADF pe rentabilități SNP ---\n")
summary(ur.df(r_ts_snp, type = "none", selectlags = "AIC"))
cat("\n--- KPSS pe rentabilități SNP ---\n")
summary(ur.kpss(r_ts_snp, type = "mu", lags = "short"))
cat("\n--- Phillips-Perron SNP ---\n")
pp.test(as.numeric(price_ts_snp))
pp.test(as.numeric(r_ts_snp))
cat("\n--- ndiffs SNP ---\n")
cat("ndiffs (KPSS):", ndiffs(r_ts_snp, test = "kpss"), "\n")
cat("ndiffs (ADF): ", ndiffs(r_ts_snp, test = "adf"),  "\n")
cat("ndiffs (PP):  ", ndiffs(r_ts_snp, test = "pp"),   "\n")

# 2.7 Changepoints în varianță SNP
cp_var_snp <- cpt.var(as.numeric(r_ts_snp), method = "PELT", penalty = "BIC")
cat("Număr changepoints SNP:", ncpts(cp_var_snp), "\n")
if (ncpts(cp_var_snp) > 0) {
  cat("Date calendaristice:\n")
  print(omv$Date[cpts(cp_var_snp)])
}
plot(cp_var_snp,
     main = "Changepoints în Varianță — Rentabilități SNP",
     ylab = "Rentabilitate (%)", xlab = "Timp",
     cpt.col = "red3", cpt.width = 3)

# 2.8 Volatilitate anualizată pe ani SNP
omv <- omv %>% mutate(an = year(Date))
omv %>%
  group_by(an) %>%
  summarise(Vol = round(sd(return_pct, na.rm = TRUE) * sqrt(252), 2)) %>%
  print()

# 2.9 GARCH SNP
N_snp        <- length(r_ts_snp)
N_TRAIN_snp  <- floor(0.80 * N_snp)
training_snp <- window(r_ts_snp, end   = time(r_ts_snp)[N_TRAIN_snp])
test_snp     <- window(r_ts_snp, start = time(r_ts_snp)[N_TRAIN_snp + 1])

spec_garch11_snp <- ugarchspec(
  variance.model     = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std"
)
fit_garch11_snp <- ugarchfit(spec = spec_garch11_snp, data = as.numeric(training_snp))

spec_egarch_snp <- ugarchspec(
  variance.model     = list(model = "eGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std"
)
fit_egarch_snp <- ugarchfit(spec = spec_egarch_snp, data = as.numeric(training_snp))

spec_gjr_snp <- ugarchspec(
  variance.model     = list(model = "gjrGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std"
)
fit_gjr_snp <- ugarchfit(spec = spec_gjr_snp, data = as.numeric(training_snp))

# Comparație AIC/BIC SNP
ic_g_snp   <- infocriteria(fit_garch11_snp)
ic_e_snp   <- infocriteria(fit_egarch_snp)
ic_gjr_snp <- infocriteria(fit_gjr_snp)

tabel_garch_snp <- data.frame(
  Model = c("sGARCH(1,1)", "eGARCH(1,1)", "GJR-GARCH(1,1)"),
  AIC   = c(ic_g_snp["Akaike",], ic_e_snp["Akaike",], ic_gjr_snp["Akaike",]),
  BIC   = c(ic_g_snp["Bayes",],  ic_e_snp["Bayes",],  ic_gjr_snp["Bayes",])
) %>% arrange(AIC)
print(tabel_garch_snp)

signbias(fit_garch11_snp)

fit_best_garch_snp <- fit_egarch_snp

# Grafic volatilitate condiționată SNP
sigma_snp  <- sigma(fit_best_garch_snp)
vol_snp_df <- data.frame(
  Date  = omv$Date[1:length(sigma_snp)],
  Sigma = as.numeric(sigma_snp) * sqrt(252)
)
ggplot(vol_snp_df, aes(x = Date, y = Sigma)) +
  geom_line(color = "darkgreen", linewidth = 0.6) +
  labs(
    title    = "Volatilitate condiționată GARCH — SNP OMV Petrom (anualizată)",
    subtitle = expression(sigma[t] %*% sqrt(252)),
    x = "Data", y = "Volatilitate anualizată (%)"
  ) +
  tema_licenta

# News Impact Curve SNP
ni_g_snp <- newsimpact(fit_garch11_snp)
ni_e_snp <- newsimpact(fit_egarch_snp)

ni_df_snp <- data.frame(
  zx    = c(ni_g_snp$zx, ni_e_snp$zx),
  zy    = c(ni_g_snp$zy, ni_e_snp$zy),
  model = rep(c("sGARCH(1,1)", "eGARCH(1,1)"), each = length(ni_g_snp$zx))
)
ggplot(ni_df_snp, aes(x = zx, y = zy, color = model)) +
  geom_line(linewidth = 1.1) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#555555", linewidth = 0.5) +
  facet_wrap(~model, scales = "free_y") +
  labs(
    title = "News Impact Curve — sGARCH vs. eGARCH (SNP)",
    x = "Șoc (z_t)", y = expression(sigma[t+1]^2)
  ) +
  tema_licenta +
  theme(legend.position = "none")

# 2.10 VaR dinamic SNP
shape_snp <- coef(fit_best_garch_snp)["shape"]
mu_snp    <- coef(fit_best_garch_snp)["mu"]
q95_snp   <- qt(0.05, df = shape_snp) / sqrt(shape_snp / (shape_snp - 2))
q99_snp   <- qt(0.01, df = shape_snp) / sqrt(shape_snp / (shape_snp - 2))

sigma_hist_snp <- sigma(fit_best_garch_snp)
VaR95_snp <- as.numeric(mu_snp) + q95_snp * as.numeric(sigma_hist_snp)
VaR99_snp <- as.numeric(mu_snp) + q99_snp * as.numeric(sigma_hist_snp)

# Backtesting VaR SNP
exceed_95_snp <- sum(as.numeric(training_snp) < VaR95_snp)
exceed_99_snp <- sum(as.numeric(training_snp) < VaR99_snp)
n_train_snp   <- length(training_snp)
cat(sprintf("\nBacktesting VaR SNP:\n"))
cat(sprintf("VaR 95%%: %d din %d (%.2f%% vs 5.00%%)\n",
            exceed_95_snp, n_train_snp, exceed_95_snp/n_train_snp*100))
cat(sprintf("VaR 99%%: %d din %d (%.2f%% vs 1.00%%)\n",
            exceed_99_snp, n_train_snp, exceed_99_snp/n_train_snp*100))

# Grafic VaR SNP
var_snp_df <- data.frame(
  Date   = omv$Date[1:length(VaR95_snp)],
  ret    = as.numeric(training_snp),
  VaR_95 = VaR95_snp,
  VaR_99 = VaR99_snp
)
ggplot(var_snp_df, aes(x = Date)) +
  geom_line(aes(y = ret),    color = "darkgreen", linewidth = 0.4, alpha = 0.7) +
  geom_line(aes(y = VaR_95), color = "orange",    linewidth = 0.9) +
  geom_line(aes(y = VaR_99), color = "red3",      linewidth = 0.9, linetype = "dashed") +
  labs(
    title    = "VaR Dinamic GARCH — SNP OMV Petrom",
    subtitle = "Portocaliu = VaR 95% | Roșu = VaR 99% | Verde = rentabilități",
    x = "Data", y = "Rentabilitate / VaR (%)"
  ) +
  tema_licenta

# PARTEA 3 — ANALIZA BIVARIATĂ VAR/VECM

# 3.1 Pregătire date comune
xom_df <- data.frame(Date = xom$Date, Price_XOM = xom$Price)
omv_df <- data.frame(Date = omv$Date, Price_OMV = omv$Price)

data_biv <- inner_join(xom_df, omv_df, by = "Date") %>%
  arrange(Date) %>%
  mutate(
    log_xom = log(Price_XOM),
    log_omv = log(Price_OMV),
    ret_xom = (log_xom - lag(log_xom)) * 100,
    ret_omv = (log_omv - lag(log_omv)) * 100
  ) %>%
  drop_na()

cat(sprintf("\n=== DATE COMUNE XOM + OMV PETROM ===\n"))
cat(sprintf("Observații comune: %d\n",    nrow(data_biv)))
cat(sprintf("Perioada:          %s – %s\n",
            as.character(min(data_biv$Date)), as.character(max(data_biv$Date))))

# 3.2 Indice normalizat
data_biv <- data_biv %>%
  mutate(idx_xom = Price_XOM / first(Price_XOM) * 100,
         idx_omv = Price_OMV / first(Price_OMV) * 100)

ggplot(data_biv, aes(x = Date)) +
  geom_line(aes(y = idx_xom, color = "XOM (NYSE, USD)"),       linewidth = 0.7) +
  geom_line(aes(y = idx_omv, color = "OMV Petrom (BVB, RON)"), linewidth = 0.7) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "gray50") +
  scale_color_manual(values = c("XOM (NYSE, USD)" = "steelblue",
                                "OMV Petrom (BVB, RON)" = "darkgreen")) +
  labs(
    title    = "Evoluție comparativă XOM vs. OMV Petrom — Indice normalizat (baza 100)",
    subtitle = "Baza 100 = 22 martie 2016",
    x = "Data", y = "Indice (baza 100)", color = "Serie"
  ) +
  tema_licenta

# 3.3 Rentabilități comparative
ggplot(data_biv, aes(x = Date)) +
  geom_line(aes(y = ret_xom, color = "XOM"),        linewidth = 0.4, alpha = 0.8) +
  geom_line(aes(y = ret_omv, color = "OMV Petrom"), linewidth = 0.4, alpha = 0.8) +
  scale_color_manual(values = c("XOM" = "steelblue", "OMV Petrom" = "darkgreen")) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red", linewidth = 0.5) +
  labs(title = "Rentabilități logaritmice zilnice — XOM vs. OMV Petrom",
       x = "Data", y = "Rentabilitate (%)", color = "Serie") +
  tema_licenta

# 3.4 Corelații
cat("\n--- Corelație rentabilități XOM–OMV ---\n")
cor.test(data_biv$ret_xom, data_biv$ret_omv)
cat("\n--- Corelație log-prețuri XOM–OMV ---\n")
cor.test(data_biv$log_xom, data_biv$log_omv)

# 3.5 Corelație rolling (63 zile)
roll_cor <- rollapply(
  data.frame(data_biv$ret_xom, data_biv$ret_omv),
  width = 63, FUN = function(x) cor(x[,1], x[,2]),
  by.column = FALSE, align = "right", fill = NA
)
roll_df <- data.frame(Date = data_biv$Date, Corelatie = roll_cor)

ggplot(roll_df %>% filter(!is.na(Corelatie)), aes(x = Date, y = Corelatie)) +
  geom_line(color = "purple", linewidth = 0.7) +
  geom_hline(yintercept = 0,     linetype = "dashed", color = "gray50") +
  geom_hline(yintercept = 0.162, linetype = "dotted", color = "red", linewidth = 0.8) +
  labs(
    title    = "Corelație rolling (63 zile) — XOM vs. OMV Petrom",
    subtitle = "Linia roșie = corelație medie globală",
    x = "Data", y = "Coeficient Pearson"
  ) +
  tema_licenta

# 3.6 Spread log-prețuri
spread <- data_biv$log_xom - data_biv$log_omv
cat(sprintf("\nSpread log-prețuri — rho AR1: %.6f\n",
            cor(spread[-length(spread)], spread[-1])))

# 4. TESTE COINTEGRARE

cat("\n--- ADF log_XOM ---\n")
summary(ur.df(data_biv$log_xom, type = "drift", selectlags = "AIC"))
cat("\n--- ADF log_OMV ---\n")
summary(ur.df(data_biv$log_omv, type = "drift", selectlags = "AIC"))

# Engle-Granger
cat("\n--- TEST ENGLE-GRANGER ---\n")
eg_reg1   <- lm(log_omv ~ log_xom, data = data_biv)
eg_resid1 <- residuals(eg_reg1)
summary(ur.df(eg_resid1, type = "none", selectlags = "AIC"))

eg_reg2   <- lm(log_xom ~ log_omv, data = data_biv)
eg_resid2 <- residuals(eg_reg2)
summary(ur.df(eg_resid2, type = "none", selectlags = "AIC"))

# Phillips-Ouliaris
cat("\n--- TEST PHILLIPS-OULIARIS ---\n")
po.test(cbind(data_biv$log_xom, data_biv$log_omv))

# Johansen
cat("\n--- TEST JOHANSEN ---\n")
Y_levels <- cbind(data_biv$log_xom, data_biv$log_omv)
colnames(Y_levels) <- c("log_XOM", "log_OMV")
var_select_levels  <- VARselect(Y_levels, lag.max = 15, type = "const")
K_jo <- var_select_levels$selection["AIC(n)"]

jo_test <- ca.jo(Y_levels, type = "trace", ecdet = "const",
                 K = K_jo, spec = "longrun")
summary(jo_test)

jo_test_eigen <- ca.jo(Y_levels, type = "eigen", ecdet = "const",
                       K = K_jo, spec = "longrun")
summary(jo_test_eigen)

# 5. MODEL VAR

Y_ret <- cbind(data_biv$ret_xom, data_biv$ret_omv)
colnames(Y_ret) <- c("ret_XOM", "ret_OMV")

var_select_ret <- VARselect(Y_ret, lag.max = 20, type = "const")
cat("Criterii informaționale:\n")
print(var_select_ret$selection)

p_opt     <- var_select_ret$selection["SC(n)"]
var_model <- VAR(Y_ret, p = p_opt, type = "const")
summary(var_model)

# Diagnosticul reziduurilor VAR
cat("\n--- Test Portmanteau ---\n")
serial.test(var_model, lags.pt = 20, type = "PT.asymptotic")
cat("\n--- Test normalitate multivariată ---\n")
normality.test(var_model)
cat("\n--- Test ARCH multivariat ---\n")
arch.test(var_model, lags.multi = 10)
cat("\n--- Stabilitate VAR ---\n")
print(roots(var_model))

# 6. VECM (ROBUSTEȚE)

vecm_model <- cajorls(jo_test, r = 1)
summary(vecm_model$rlm)

# 7. CAUZALITATE GRANGER

cat("\n--- XOM → OMV Petrom ---\n")
causality(var_model, cause = "ret_XOM")
cat("\n--- OMV Petrom → XOM ---\n")
causality(var_model, cause = "ret_OMV")

# 8. FUNCȚII IMPULS-RĂSPUNS (IRF)

irf_ortho <- irf(var_model, n.ahead = 20, boot = TRUE,
                 runs = 1000, ci = 0.95, ortho = TRUE)
plot(irf_ortho)

irf_gen <- irf(var_model, n.ahead = 20, boot = TRUE,
               runs = 1000, ci = 0.95, ortho = FALSE)
plot(irf_gen)

irf_cum <- irf(var_model, n.ahead = 20, boot = TRUE,
               runs = 1000, cumulative = TRUE, ortho = TRUE)
plot(irf_cum)

# 9. DESCOMPUNEREA VARIANȚEI (FEVD)

fevd_result <- fevd(var_model, n.ahead = 20)
print(fevd_result)
plot(fevd_result, main = "FEVD — XOM și OMV Petrom")

fevd_omv <- fevd_result$ret_OMV
cat("\nFEVD ret_OMV:\n")
for (h in c(1, 5, 10, 20)) {
  cat(sprintf("Lag %2d: XOM=%.2f%%, OMV=%.2f%%\n",
              h, fevd_omv[h, "ret_XOM"] * 100, fevd_omv[h, "ret_OMV"] * 100))
}

# 10. PROGNOZE MULTIVARIATE VAR

var_final <- VAR(Y_ret, p = p_opt, type = "const")
fc_var    <- predict(var_final, n.ahead = 30, ci = 0.95)
fanchart(fc_var, main = "Fan Chart — Prognoze VAR (95% CI)")

# Evaluare out-of-sample VAR
N_biv    <- nrow(Y_ret)
N_tr_biv <- floor(0.80 * N_biv)
Y_train  <- Y_ret[1:N_tr_biv, ]
Y_test   <- Y_ret[(N_tr_biv + 1):N_biv, ]

var_train <- VAR(Y_train, p = p_opt, type = "const")
fc_test   <- predict(var_train, n.ahead = nrow(Y_test))

err_xom_var <- Y_test[, "ret_XOM"] - fc_test$fcst$ret_XOM[, "fcst"]
err_omv_var <- Y_test[, "ret_OMV"] - fc_test$fcst$ret_OMV[, "fcst"]

cat("\n--- Acuratețe VAR out-of-sample ---\n")
cat(sprintf("XOM        — RMSE: %.6f | MAE: %.6f\n",
            sqrt(mean(err_xom_var^2)), mean(abs(err_xom_var))))
cat(sprintf("OMV Petrom — RMSE: %.6f | MAE: %.6f\n",
            sqrt(mean(err_omv_var^2)), mean(abs(err_omv_var))))
