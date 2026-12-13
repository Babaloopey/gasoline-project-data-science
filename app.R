library(shiny)
library(tidyverse)
library(lubridate)
library(readxl)

source("R/01_prepare_data.R")
source("R/02_models.R")

# Fitted once at startup; the model tabs only refit on the prepared data.
prepared     <- prepare_data()
model_data   <- build_model_data(prepared)
data_start   <- min(prepared$date)
data_end     <- max(prepared$date)
lag_sel      <- lag_selection(model_data)
model_months <- sort(unique(model_data$date))

war_line <- as.Date("2022-02-24")

data_ui <- sidebarLayout(
  sidebarPanel(
    # A step of one day instead of ~31: fixed month-sized steps drift and skip
    # months; the server rounds the selection down to whole months.
    sliderInput("date_range", "Select period:",
                min = data_start, max = data_end,
                value = c(as.Date("2019-01-01"), data_end),
                timeFormat = "%m/%Y", step = 1),
    helpText("EU = euro-area average (countries that use the euro). All prices include taxes.")
  ),

  mainPanel(
    tabsetPanel(
      tabPanel("Petrol 95",
               br(),
               plotOutput("plot_benzin")),

      tabPanel("Diesel",
               br(),
               plotOutput("plot_diesel")),

      tabPanel("Heating oil",
               br(),
               plotOutput("plot_heizoel"),
               br(),
               p("Switzerland: CPI average price, purchase volume 3,001 - 6,000 l (CHF/100 l -> CHF/l). ",
                 "EU: Weekly Oil Bulletin, heating gas oil (EUR/1000 l -> EUR/l).")),

      tabPanel("Exchange rate EUR/CHF",
               br(),
               plotOutput("plot_fx"),
               br(),
               p("Monthly average: CHF per 1 EUR. Dashed line = 24.02.2022 (start of the war in Ukraine).")),

      tabPanel("Petrol 95 in CHF",
               br(),
               plotOutput("plot_benzin_chf"),
               br(),
               plotOutput("plot_benzin_diff")),

      tabPanel("Diesel in CHF",
               br(),
               plotOutput("plot_diesel_chf"),
               br(),
               plotOutput("plot_diesel_diff")),

      tabPanel("Heating oil in CHF",
               br(),
               plotOutput("plot_heizoel_chf"),
               br(),
               plotOutput("plot_heizoel_diff")),

      tabPanel("Heating degree days",
               br(),
               plotOutput("plot_hgt"),
               br(),
               plotOutput("plot_hgt_saison"),
               br(),
               p("Heating degree days (HDD) Switzerland, weighted (SFOE). The colder the month, the higher the value. ",
                 "Dashed line = 24.02.2022 (start of the war in Ukraine)."))
    )
  )
)

model_ui <- sidebarLayout(
  sidebarPanel(
    sliderInput("m_k", "Number of lags K (months):", min = 0, max = MAXLAG, value = 1, step = 1),
    helpText("K = 1 means: the Swiss price reacts to the EU change in the same month and in the previous month. ",
             "One lag captures nearly all of the effect; more lags barely improve the model."),
    helpText("EU = euro-area average (countries that use the euro). All prices include taxes."),
    conditionalPanel(
      "input.model_tab == 'war'",
      checkboxInput("m4_excl", "Exclude the price shock from 03/2026", value = TRUE)
    ),
    conditionalPanel(
      "input.model_tab == 'forecast' || input.model_tab == 'simulator'",
      selectInput("m_fuel", "Fuel:", choices = unname(FUEL_LABELS))
    ),
    conditionalPanel(
      "input.model_tab == 'forecast'",
      sliderInput("oos_end", "Train until:",
                  min = as.Date("2010-01-01"), max = model_months[length(model_months) - 12],
                  value = as.Date("2021-12-01"), timeFormat = "%m/%Y", step = 1)
    ),
    conditionalPanel(
      "input.model_tab == 'simulator'",
      sliderInput("sim_eur", "Change of the EU price in EUR (%):", min = -30, max = 30, value = 10, step = 1),
      sliderInput("sim_fx", "Change of the exchange rate CHF per EUR (%):", min = -15, max = 15, value = 0, step = 1),
      helpText("Negative exchange-rate change = the franc gets stronger.")
    ),
    width = 3
  ),

  mainPanel(
    tabsetPanel(
      id = "model_tab",

      tabPanel("Pass-through (M1)", value = "m1",
               br(),
               p("The model explains the monthly change of the Swiss price (in %) by the change of the EU price ",
                 "in CHF in the same month and in the K previous months. The cumulative pass-through is the sum ",
                 "of all coefficients: the share of an EU price change that reaches Swiss prices."),
               plotOutput("plot_m1_coef"),
               br(),
               uiOutput("text_m1"),
               tableOutput("table_m1")),

      tabPanel("Lag selection", value = "lags",
               br(),
               p("Model fit (adjusted R²) and AIC for 0 to ", MAXLAG, " lags. ",
                 "The dashed line marks the selected K."),
               plotOutput("plot_lags"),
               tableOutput("table_lags")),

      tabPanel("EUR price vs. exchange rate (M2)", value = "m2",
               br(),
               p("The EU price in CHF changes either because the price in euros changes or because the exchange ",
                 "rate changes. If both are passed on equally, the points are at the same height. One likely reason for a ",
                 "lower exchange-rate effect: a large share of the price is tax, which does not change with the exchange rate."),
               plotOutput("plot_m2"),
               uiOutput("text_m2"),
               tableOutput("table_m2")),

      tabPanel("Weather (M3)", value = "weather",
               br(),
               p("Each point is one month. If cold weather raised prices, the points for heating oil would rise to the ",
                 "right. Petrol and diesel are not used for heating and serve as a comparison."),
               plotOutput("plot_m3"),
               uiOutput("text_m3"),
               tableOutput("table_m3")),

      tabPanel("Pre-war vs. war (M4)", value = "war",
               br(),
               p("Cumulative pass-through before the war and from 03/2022. The war dummy measures an additional ",
                 "monthly Swiss price increase that is not explained by EU prices."),
               plotOutput("plot_m4"),
               uiOutput("text_m4"),
               tableOutput("table_m4")),

      tabPanel("Forecast", value = "forecast",
               br(),
               p("The models are trained only on data up to the selected month. After that, the actual EU prices ",
                 "and exchange rates are fed in and the Swiss price is predicted from them. If the actual price is ",
                 "above the forecast, it rose more than the old pattern would suggest."),
               plotOutput("plot_oos", height = "450px"),
               tableOutput("table_oos")),

      tabPanel("Simulator", value = "simulator",
               br(),
               p("What happens to the Swiss price if the EU price or the exchange rate changes once? ",
                 "Based on model M2 over the full period. The dashed line shows a complete pass-through."),
               uiOutput("text_sim"),
               plotOutput("plot_sim"))
    ),
    width = 9
  )
)

ui <- navbarPage(
  "Fuel prices Switzerland vs. EU",
  tabPanel("Data comparison", data_ui),
  tabPanel("Models", model_ui)
)

server <- function(input, output, session) {

  data_ch <- reactive({
    read_ch() %>%
      select(Date = date, Benzin95 = ch_benzin, Diesel = ch_diesel, Heizoel = ch_heizoel)
  })

  data_eu <- reactive({
    read_eu() %>%
      select(Date = date, Benzin95 = eu_benzin, Diesel = eu_diesel, Heizoel = eu_heizoel)
  })

  data_fx <- reactive({
    read_fx() %>% select(Date = date, EUR_CHF = eur_chf)
  })

  # Cooling degree days in the file are not used.
  data_hgt <- reactive({
    read_csv(file.path(RAW_DIR, "Heizgradtage und Kühlgradtage.csv"), show_col_types = FALSE) %>%
      mutate(Date = make_date(Jahr, Monat, 1),
             HGT = as.numeric(HGT)) %>%
      filter(!is.na(Date), !is.na(HGT)) %>%
      select(Date, Year = Jahr, Month = Monat, HGT)
  })

  in_range <- function(df) {
    months <- floor_date(as.Date(input$date_range), "month")
    df %>% filter(Date >= months[1] & Date <= months[2])
  }

  filtered_hgt <- reactive(in_range(data_hgt()))
  filtered_fx  <- reactive(in_range(data_fx()))

  merge_fuel <- function(col) {
    ch <- data_ch() %>% select(Date, Switzerland = all_of(col))
    eu <- data_eu() %>% select(Date, EU = all_of(col))
    inner_join(ch, eu, by = "Date") %>%
      filter(!is.na(Switzerland) | !is.na(EU)) %>%
      in_range()
  }

  merged_benzin  <- reactive(merge_fuel("Benzin95"))
  merged_diesel  <- reactive(merge_fuel("Diesel"))
  merged_heizoel <- reactive(merge_fuel("Heizoel"))

  plot_compare <- function(df, product) {
    req(nrow(df) > 0)
    df %>%
      pivot_longer(cols = c(Switzerland, EU), names_to = "Region", values_to = "Price") %>%
      ggplot(aes(x = Date, y = Price, color = Region)) +
      geom_line(linewidth = 1, na.rm = TRUE) +
      labs(title = paste0("Monthly price comparison: ", product, " (Switzerland vs. EU)"),
           y = "Price per litre (CHF / EUR)", x = "Period") +
      theme_minimal(base_size = 14)
  }

  output$plot_benzin  <- renderPlot(plot_compare(merged_benzin(), "Petrol 95"))
  output$plot_diesel  <- renderPlot(plot_compare(merged_diesel(), "Diesel"))
  output$plot_heizoel <- renderPlot(plot_compare(merged_heizoel(), "Heating oil"))

  output$plot_fx <- renderPlot({
    df <- filtered_fx()
    req(nrow(df) > 0)

    ggplot(df, aes(x = Date, y = EUR_CHF)) +
      geom_line(linewidth = 1, color = "steelblue") +
      geom_vline(xintercept = war_line, linetype = "dashed", color = "grey40") +
      labs(title = "Monthly exchange rate EUR/CHF",
           y = "CHF per 1 EUR", x = "Period") +
      theme_minimal(base_size = 14)
  })

  output$plot_hgt <- renderPlot({
    df <- filtered_hgt()
    req(nrow(df) > 0)

    ggplot(df, aes(x = Date, y = HGT)) +
      geom_col(fill = "#1f77b4", width = 25) +
      geom_vline(xintercept = war_line, linetype = "dashed", color = "grey40") +
      labs(title = "Monthly heating degree days Switzerland",
           y = "Heating degree days (HDD)", x = "Period") +
      theme_minimal(base_size = 14)
  })

  output$plot_hgt_saison <- renderPlot({
    df <- filtered_hgt()
    req(nrow(df) > 0)

    ggplot(df, aes(x = Month, y = HGT, group = Year, color = factor(Year))) +
      geom_line(linewidth = 1) +
      geom_point(size = 1.5) +
      scale_x_continuous(breaks = 1:12, labels = month.abb) +
      labs(title = "Seasonal pattern of heating degree days by year",
           y = "Heating degree days (HDD)", x = "Month", color = "Year") +
      theme_minimal(base_size = 14)
  })

  # ---------------------------------------------------------------------------
  # EU prices converted from EUR to CHF with the monthly exchange rate
  # ---------------------------------------------------------------------------

  add_fx <- function(merged_df) {
    merged_df %>%
      inner_join(data_fx(), by = "Date") %>%
      mutate(
        EU_CHF = EU * EUR_CHF,
        Diff_raw = Switzerland - EU,
        Diff_conv = Switzerland - EU_CHF
      )
  }

  merged_benzin_chf  <- reactive(add_fx(merged_benzin()))
  merged_diesel_chf  <- reactive(add_fx(merged_diesel()))
  merged_heizoel_chf <- reactive(add_fx(merged_heizoel()))

  plot_chf <- function(df, product) {
    req(nrow(df) > 0)
    df_long <- df %>%
      select(Date,
             `Switzerland (CHF)` = Switzerland,
             `EU original (EUR)` = EU,
             `EU converted (CHF)` = EU_CHF) %>%
      pivot_longer(-Date, names_to = "Series", values_to = "Price")

    ggplot(df_long, aes(x = Date, y = Price, color = Series, linetype = Series)) +
      geom_line(linewidth = 1, na.rm = TRUE) +
      geom_vline(xintercept = war_line, linetype = "dashed", color = "grey40") +
      scale_color_manual(values = c("Switzerland (CHF)" = "#d62728",
                                    "EU original (EUR)" = "#7f7f7f",
                                    "EU converted (CHF)" = "#1f77b4")) +
      scale_linetype_manual(values = c("Switzerland (CHF)" = "solid",
                                       "EU original (EUR)" = "dotted",
                                       "EU converted (CHF)" = "solid")) +
      labs(title = paste0("Price comparison ", product, ": EU in EUR vs. EU in CHF"),
           y = "Price per litre", x = "Period", color = NULL, linetype = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  }

  plot_diff <- function(df, product) {
    req(nrow(df) > 0)
    df_long <- df %>%
      select(Date,
             `without conversion (CHF - EUR)` = Diff_raw,
             `with conversion (CHF - CHF)` = Diff_conv) %>%
      pivot_longer(-Date, names_to = "Difference", values_to = "Value")

    ggplot(df_long, aes(x = Date, y = Value, color = Difference)) +
      geom_hline(yintercept = 0, color = "grey60") +
      geom_line(linewidth = 1, na.rm = TRUE) +
      geom_vline(xintercept = war_line, linetype = "dashed", color = "grey40") +
      scale_color_manual(values = c("without conversion (CHF - EUR)" = "#7f7f7f",
                                    "with conversion (CHF - CHF)" = "#1f77b4")) +
      labs(title = paste0("Price difference Switzerland - EU: ", product),
           y = "Difference per litre", x = "Period", color = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  }

  output$plot_benzin_chf  <- renderPlot(plot_chf(merged_benzin_chf(), "Petrol 95"))
  output$plot_benzin_diff <- renderPlot(plot_diff(merged_benzin_chf(), "Petrol 95"))

  output$plot_diesel_chf  <- renderPlot(plot_chf(merged_diesel_chf(), "Diesel"))
  output$plot_diesel_diff <- renderPlot(plot_diff(merged_diesel_chf(), "Diesel"))

  output$plot_heizoel_chf  <- renderPlot(plot_chf(merged_heizoel_chf(), "Heating oil"))
  output$plot_heizoel_diff <- renderPlot(plot_diff(merged_heizoel_chf(), "Heating oil"))

  # ---------------------------------------------------------------------------
  # Models
  # ---------------------------------------------------------------------------

  pct <- function(x) paste0(formatC(100 * x, format = "f", digits = 0), " %")
  num <- function(x, d = 2) formatC(x, format = "f", digits = d)
  fuel_factor <- function(x) factor(x, levels = FUEL_LABELS)
  k_label <- function(K) if (K == 0) "in the same month" else paste0("within ", K + 1, " months")

  m1 <- reactive(m1_results(model_data, input$m_k))

  output$plot_m1_coef <- renderPlot({
    m1()$coefs %>%
      mutate(fuel = fuel_factor(fuel)) %>%
      ggplot(aes(factor(lag), estimate)) +
      geom_hline(yintercept = 0, color = "grey60") +
      geom_col(fill = "#1f77b4", alpha = 0.8) +
      geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.2) +
      facet_wrap(~ fuel) +
      labs(title = "Effect of a 1 % EU price change on the Swiss price",
           subtitle = "By lag in months, with 95 % confidence interval (Newey-West)",
           x = "Lag (months)", y = "Coefficient") +
      theme_minimal(base_size = 14)
  })

  output$text_m1 <- renderUI({
    cum <- m1()$cum
    tags$ul(lapply(seq_len(nrow(cum)), function(i) {
      r <- cum[i, ]
      tags$li(tags$b(r$fuel), ": ", pct(r$estimate), " of an EU price change reaches Swiss prices ",
              k_label(input$m_k), " (95 % CI ", pct(r$ci_low), " to ", pct(r$ci_high), ")",
              if (input$m_k > 0) paste0(", ", pct(r$share0), " of it in the same month"), ".")
    }))
  })

  output$table_m1 <- renderTable({
    m1()$cum %>%
      transmute(Fuel = fuel,
                `Cumulative pass-through` = estimate,
                `CI low` = ci_low, `CI high` = ci_high,
                `Share in same month` = share0,
                `R²` = R2, `adj. R²` = adj_R2, Months = as.integer(n))
  }, digits = 3)

  output$plot_lags <- renderPlot({
    lag_sel %>%
      mutate(fuel = fuel_factor(fuel)) %>%
      ggplot(aes(K, adj_R2, color = fuel)) +
      geom_vline(xintercept = input$m_k, linetype = "dashed", color = "grey40") +
      geom_line(linewidth = 1) +
      geom_point(size = 2.5) +
      scale_x_continuous(breaks = 0:MAXLAG) +
      labs(title = "Model fit by number of lags",
           x = "Number of lags K", y = "Adjusted R²", color = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  })

  output$table_lags <- renderTable({
    lag_sel %>%
      group_by(fuel) %>%
      mutate(`Best K (AIC)` = K[which.min(AIC)]) %>%
      ungroup() %>%
      select(Fuel = fuel, K, AIC, `Best K (AIC)`) %>%
      pivot_wider(names_from = K, values_from = AIC, names_prefix = "AIC K=") %>%
      relocate(`Best K (AIC)`, .after = last_col())
  }, digits = 1)

  m2 <- reactive(m2_results(model_data, input$m_k))

  output$plot_m2 <- renderPlot({
    m2() %>%
      mutate(fuel = fuel_factor(fuel)) %>%
      ggplot(aes(fuel, estimate, color = source)) +
      geom_hline(yintercept = 0, color = "grey60") +
      geom_hline(yintercept = 1, color = "grey60", linetype = "dotted") +
      geom_pointrange(aes(ymin = ci_low, ymax = ci_high), position = position_dodge(width = 0.4),
                      linewidth = 1, size = 0.8) +
      scale_color_manual(values = c("#1f77b4", "#ff7f0e")) +
      labs(title = "Cumulative pass-through by source of the price change",
           subtitle = "95 % confidence interval (Newey-West); dotted line = complete pass-through",
           x = NULL, y = "Pass-through", color = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  })

  output$text_m2 <- renderUI({
    d <- m2() %>%
      select(fuel, source, estimate, p_equal) %>%
      pivot_wider(names_from = source, values_from = estimate)
    tags$ul(lapply(seq_len(nrow(d)), function(i) {
      r <- d[i, ]
      tags$li(tags$b(r$fuel), ": changes of the euro price are passed on at ", pct(r$`EU price in EUR`),
              ", exchange-rate changes at ", pct(r$`EUR/CHF exchange rate`), ". ",
              if (r$p_equal < 0.05) "The difference is significant" else "The difference is not significant",
              " (p = ", num(r$p_equal, 3), ").")
    }))
  })

  output$table_m2 <- renderTable({
    m2() %>%
      transmute(Fuel = fuel, Source = source, `Pass-through` = estimate,
                `CI low` = ci_low, `CI high` = ci_high, `p (equal)` = p_equal, `R²` = R2)
  }, digits = 3)

  m3 <- reactive(m3_results(model_data, input$m_k))

  output$plot_m3 <- renderPlot({
    ggplot(model_data, aes(hgt_anom, d_ch)) +
      geom_hline(yintercept = 0, color = "grey60") +
      geom_vline(xintercept = 0, color = "grey60") +
      geom_point(color = "#1f77b4", alpha = 0.5) +
      geom_smooth(method = "lm", formula = y ~ x, color = "#d62728") +
      facet_wrap(~ fuel) +
      labs(title = "Weather and Swiss price changes",
           subtitle = "Red line = linear trend with 95 % confidence band",
           x = "Heating degree days vs. 1991-2020 norm (right = colder)", y = "Monthly price change (%)") +
      theme_minimal(base_size = 14)
  })

  output$text_m3 <- renderUI({
    d <- m3()
    tags$ul(lapply(seq_len(nrow(d)), function(i) {
      r <- d[i, ]
      tags$li(tags$b(r$fuel), ": weather and season ",
              if (r$p_f < 0.05) "improve the model significantly" else "do not improve the model significantly",
              " (p = ", num(r$p_f, 3), ").")
    }))
  })

  output$table_m3 <- renderTable({
    m3() %>%
      transmute(Fuel = fuel, `Effect per 100 HDD (%)` = estimate,
                `CI low` = ci_low, `CI high` = ci_high,
                `adj. R² without weather` = adj_R2_m1, `adj. R² with weather` = adj_R2_m3,
                `p (F-test)` = p_f)
  }, digits = 3)

  m4 <- reactive(m4_results(model_data, input$m_k, input$m4_excl))

  output$plot_m4 <- renderPlot({
    m4() %>%
      mutate(fuel = fuel_factor(fuel),
             period = factor(period, levels = c("pre-war", "war period"))) %>%
      ggplot(aes(fuel, estimate, color = period)) +
      geom_hline(yintercept = 0, color = "grey60") +
      geom_pointrange(aes(ymin = ci_low, ymax = ci_high), position = position_dodge(width = 0.4),
                      linewidth = 1, size = 0.8) +
      scale_color_manual(values = c("grey40", "#d62728")) +
      labs(title = "Cumulative pass-through before and during the war",
           subtitle = "95 % confidence interval (Newey-West)",
           x = NULL, y = "Pass-through", color = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  })

  output$text_m4 <- renderUI({
    d <- m4() %>% distinct(fuel, p_interaction, war_coef, war_p)
    tags$ul(lapply(seq_len(nrow(d)), function(i) {
      r <- d[i, ]
      tags$li(tags$b(r$fuel), ": the pass-through ",
              if (r$p_interaction < 0.05) "changed significantly" else "did not change significantly",
              " (p = ", num(r$p_interaction, 3), "). Additional price increase during the war: ",
              num(r$war_coef), " % per month (p = ", num(r$war_p, 3), ").")
    }))
  })

  output$table_m4 <- renderTable({
    m4() %>%
      transmute(Fuel = fuel, Period = period, `Pass-through` = estimate,
                `CI low` = ci_low, `CI high` = ci_high,
                `p (change)` = p_interaction,
                `War dummy (%/month)` = war_coef, `p dummy` = war_p)
  }, digits = 3)

  oos <- reactive({
    oos_forecast(model_data, input$m_fuel, floor_date(as.Date(input$oos_end), "month"), input$m_k)
  })

  output$plot_oos <- renderPlot({
    res <- oos()
    train_end <- max(res$train$date)
    actual <- bind_rows(res$train, res$path) %>%
      filter(date >= train_end %m-% years(4)) %>%
      transmute(date, Series = "Actual price", Price = ch)
    pred <- res$path %>%
      select(date, `Forecast M1 (EU price in CHF)` = pred_a,
             `Forecast M2 (EUR price + exchange rate)` = pred_b) %>%
      pivot_longer(-date, names_to = "Series", values_to = "Price")

    ggplot(bind_rows(actual, pred), aes(date, Price, color = Series, linetype = Series)) +
      annotate("rect", xmin = SHOCK_2026, xmax = max(model_data$date), ymin = -Inf, ymax = Inf,
               fill = "grey50", alpha = 0.10) +
      geom_vline(xintercept = train_end, color = "black", linewidth = 0.4) +
      geom_vline(xintercept = war_line, linetype = "dashed", color = "grey40") +
      geom_line(linewidth = 1) +
      scale_color_manual(values = c("Actual price" = "black",
                                    "Forecast M1 (EU price in CHF)" = "#1f77b4",
                                    "Forecast M2 (EUR price + exchange rate)" = "#ff7f0e")) +
      scale_linetype_manual(values = c("Actual price" = "solid",
                                       "Forecast M1 (EU price in CHF)" = "dashed",
                                       "Forecast M2 (EUR price + exchange rate)" = "dashed")) +
      labs(title = paste0(input$m_fuel, ": actual price vs. forecast"),
           subtitle = paste0("Trained until ", format(train_end, "%m/%Y"),
                             " (solid line); dashed = start of the war; grey = 2026 price shock"),
           x = NULL, y = "CHF per litre", color = NULL, linetype = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  })

  output$table_oos <- renderTable(oos()$metrics, digits = 3)

  sim <- reactive(simulate_shock(model_data, input$m_fuel, input$m_k, input$sim_eur, input$sim_fx))

  output$text_sim <- renderUI({
    s <- sim()
    end <- s[nrow(s), ]
    full <- s$p_last[1] * exp((input$sim_eur + input$sim_fx) / 100)
    tags$p(
      "Last price (", format(s$last_date[1], "%m/%Y"), "): ", tags$b(num(s$p_last[1]), " CHF/l"), ". ",
      if (input$m_k == 0) "In the same month" else paste0("After ", input$m_k, if (input$m_k == 1) " month" else " months"),
      " the model expects ", tags$b(num(end$price), " CHF/l"), " (", num(end$price - s$p_last[1]), " CHF/l). ",
      "With complete pass-through it would be ", num(full), " CHF/l."
    )
  })

  output$plot_sim <- renderPlot({
    s <- sim()
    s %>%
      transmute(lag,
                `EU price in EUR` = cumsum(effect_eur),
                `Exchange rate` = cumsum(effect_fx)) %>%
      pivot_longer(-lag, names_to = "Source", values_to = "Contribution") %>%
      ggplot(aes(factor(lag), Contribution, fill = Source)) +
      geom_hline(yintercept = 0, color = "grey60") +
      geom_col(width = 0.6) +
      geom_hline(yintercept = input$sim_eur + input$sim_fx, linetype = "dashed", color = "grey30") +
      geom_point(data = s, aes(factor(lag), cum), inherit.aes = FALSE, size = 3) +
      scale_fill_manual(values = c("EU price in EUR" = "#1f77b4", "Exchange rate" = "#ff7f0e")) +
      labs(title = paste0(input$m_fuel, ": cumulative change of the Swiss price"),
           subtitle = "Bars = contributions, point = total, dashed = complete pass-through",
           x = "Months after the change", y = "Change in %", fill = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  })
}

shinyApp(ui = ui, server = server)
