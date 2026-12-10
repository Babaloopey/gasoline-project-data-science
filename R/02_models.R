suppressPackageStartupMessages({
  library(broom)
  library(lmtest)
  library(sandwich)
})

MAXLAG     <- 6
SHOCK_2026 <- as.Date("2026-03-01")

FUEL_LABELS <- c(benzin = "Petrol 95", diesel = "Diesel", heizoel = "Heating oil")

# One row per fuel and month. d_eu = d_eur + d_fx holds exactly because all
# changes are log differences.
build_model_data <- function(df, maxlag = MAXLAG) {
  long <- map_dfr(FUELS, function(f) {
    eu_col <- paste0("eu_", f)
    df %>% transmute(
      date, year, month, war, hgt_anom,
      fuel  = FUEL_LABELS[[f]],
      ch    = .data[[paste0("ch_", f)]],
      d_ch  = .data[[paste0("d_ch_", f)]],
      d_eu  = .data[[paste0("d_eu_", f)]],
      d_eur = 100 * (log(.data[[eu_col]]) - log(dplyr::lag(.data[[eu_col]]))),
      d_fx  = d_eur_chf
    )
  }) %>%
    mutate(fuel = factor(fuel, levels = FUEL_LABELS)) %>%
    group_by(fuel) %>%
    arrange(date, .by_group = TRUE)

  for (v in c("d_eu", "d_eur", "d_fx")) for (k in 1:maxlag) {
    long <- long %>% mutate("{v}_l{k}" := dplyr::lag(.data[[v]], k))
  }

  # Same sample for every lag length, so models with different K stay comparable.
  long %>%
    ungroup() %>%
    filter(date >= PERIOD_START %m+% months(maxlag + 1))
}

lag_terms <- function(v, K) c(v, if (K > 0) paste0(v, "_l", 1:K))
fit_lm    <- function(data, rhs) lm(reformulate(rhs, "d_ch"), data = data)
nw        <- function(m) NeweyWest(m, lag = 3, prewhite = FALSE)
tidy_nw   <- function(m) tidy(coeftest(m, vcov. = nw(m)))
ones      <- function(terms) setNames(rep(1, length(terms)), terms)

# weights is a named vector, e.g. c(d_eu = 1, d_eu_l1 = 1) for the cumulative pass-through.
lin_comb <- function(m, weights) {
  a <- setNames(rep(0, length(coef(m))), names(coef(m)))
  a[names(weights)] <- weights
  est <- sum(a * coef(m))
  se  <- sqrt(drop(t(a) %*% nw(m) %*% a))
  tibble(estimate = est, se = se,
         ci_low = est - 1.96 * se, ci_high = est + 1.96 * se,
         p = 2 * pnorm(-abs(est / se)))
}

split_by_fuel <- function(est) split(est, est$fuel, drop = TRUE)

lag_selection <- function(est) {
  map_dfr(split_by_fuel(est), function(d) {
    map_dfr(0:MAXLAG, function(K) {
      m <- fit_lm(d, lag_terms("d_eu", K))
      tibble(K = K, AIC = AIC(m), adj_R2 = summary(m)$adj.r.squared)
    })
  }, .id = "fuel")
}

m1_results <- function(est, K) {
  rhs <- lag_terms("d_eu", K)
  models <- map(split_by_fuel(est), fit_lm, rhs = rhs)

  coefs <- map_dfr(models, tidy_nw, .id = "fuel") %>%
    filter(term != "(Intercept)") %>%
    mutate(lag = as.integer(str_extract(term, "\\d+$")) %>% replace_na(0L),
           ci_low = estimate - 1.96 * std.error,
           ci_high = estimate + 1.96 * std.error)

  cum <- map_dfr(models, function(m) {
    lin_comb(m, ones(rhs)) %>%
      mutate(share0 = coef(m)[["d_eu"]] / sum(coef(m)[rhs]),
             R2 = summary(m)$r.squared,
             adj_R2 = summary(m)$adj.r.squared,
             n = nobs(m))
  }, .id = "fuel")

  list(models = models, coefs = coefs, cum = cum)
}

m2_results <- function(est, K) {
  eur <- lag_terms("d_eur", K)
  fx  <- lag_terms("d_fx", K)
  map_dfr(split_by_fuel(est), function(d) {
    m <- fit_lm(d, c(eur, fx))
    diff <- lin_comb(m, c(ones(eur), -ones(fx)))
    bind_rows(
      lin_comb(m, ones(eur)) %>% mutate(source = "EU price in EUR"),
      lin_comb(m, ones(fx))  %>% mutate(source = "EUR/CHF exchange rate")
    ) %>%
      mutate(difference = diff$estimate, p_equal = diff$p, R2 = summary(m)$r.squared)
  }, .id = "fuel")
}

# M1 plus heating-degree-day anomaly and calendar month, compared with M1 (F-test).
m3_results <- function(est, K) {
  rhs <- lag_terms("d_eu", K)
  map_dfr(split_by_fuel(est), function(d) {
    m_r <- fit_lm(d, rhs)
    m   <- fit_lm(d, c(rhs, "hgt_anom", "factor(month)"))
    lin_comb(m, c(hgt_anom = 100)) %>%
      mutate(adj_R2_m1 = summary(m_r)$adj.r.squared,
             adj_R2_m3 = summary(m)$adj.r.squared,
             p_f = anova(m_r, m)$`Pr(>F)`[2])
  }, .id = "fuel")
}

m4_results <- function(est, K, exclude_shock = TRUE) {
  d   <- if (exclude_shock) filter(est, date < SHOCK_2026) else est
  rhs <- lag_terms("d_eu", K)
  int <- paste0(rhs, ":war")
  map_dfr(split_by_fuel(d), function(x) {
    m_r <- fit_lm(x, c(rhs, "war"))
    m   <- fit_lm(x, c(rhs, "war", int))
    wd  <- tidy_nw(m_r) %>% filter(term == "war")
    bind_rows(
      lin_comb(m, ones(rhs)) %>% mutate(period = "pre-war"),
      lin_comb(m, c(ones(rhs), ones(int))) %>% mutate(period = "war period")
    ) %>%
      mutate(p_interaction = waldtest(m_r, m, vcov = nw)$`Pr(>F)`[2],
             war_coef = wd$estimate,
             war_p = wd$p.value)
  }, .id = "fuel")
}

# Trains M1 and M2 up to train_end, then chains the predicted monthly changes
# from the last observed price to a predicted price level.
oos_forecast <- function(est, fuel, train_end, K) {
  d     <- est %>% filter(.data$fuel == !!fuel)
  train <- d %>% filter(date <= train_end)
  test  <- d %>% filter(date >  train_end)
  p0    <- train$ch[nrow(train)]

  m_a <- fit_lm(train, lag_terms("d_eu", K))
  m_b <- fit_lm(train, c(lag_terms("d_eur", K), lag_terms("d_fx", K)))

  path <- test %>%
    mutate(pred_d_a = predict(m_a, newdata = test),
           pred_d_b = predict(m_b, newdata = test),
           pred_a = p0 * exp(cumsum(pred_d_a) / 100),
           pred_b = p0 * exp(cumsum(pred_d_b) / 100))

  metrics <- tibble(
    Model = c("M1: EU price in CHF", "M2: EUR price and exchange rate separately"),
    `RMSE training (pp)` = c(sqrt(mean(residuals(m_a)^2)), sqrt(mean(residuals(m_b)^2))),
    `RMSE test (pp)` = c(sqrt(mean((path$d_ch - path$pred_d_a)^2)),
                             sqrt(mean((path$d_ch - path$pred_d_b)^2))),
    `Mean level deviation (CHF/l)` = c(mean(path$ch - path$pred_a), mean(path$ch - path$pred_b))
  )

  list(train = train, path = path, metrics = metrics)
}

# Response of the Swiss price to a one-off shock in month 0, based on M2 fitted
# on the full sample. The intercept (average drift) is left out on purpose, so
# the result shows only the effect of the shock itself.
simulate_shock <- function(est, fuel, K, shock_eur, shock_fx) {
  d <- est %>% filter(.data$fuel == !!fuel)
  m <- fit_lm(d, c(lag_terms("d_eur", K), lag_terms("d_fx", K)))
  b <- coef(m)
  p_last <- d$ch[nrow(d)]

  tibble(
    lag = 0:K,
    effect_eur = b[lag_terms("d_eur", K)] * shock_eur,
    effect_fx  = b[lag_terms("d_fx", K)] * shock_fx
  ) %>%
    mutate(effect = effect_eur + effect_fx,
           cum = cumsum(effect),
           price = p_last * exp(cum / 100),
           p_last = p_last,
           last_date = max(d$date))
}
