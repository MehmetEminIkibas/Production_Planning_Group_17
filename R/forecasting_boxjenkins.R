# Box-Jenkins forecasting: AR, MA, ARMA and ARIMA models.
# One module is reused for the four menu items; `type` decides which orders
# (p, d, q) the user can set. Models are fitted with stats::arima.
# The "Suggested Model" page at the end of this file compares all orders and
# suggests one model for the data.


# ---------------------------------------------------------------------------
# Calculations
# ---------------------------------------------------------------------------

fc_arima_fit <- function(y, p, d, q) {
  tryCatch(
    suppressWarnings(arima(y, order = c(p, d, q), include.mean = (d == 0), method = "CSS-ML")),
    error = function(e) NULL
  )
}

# Standard deviation of the series after differencing 0, 1, ..., max_d times
fc_diff_sd <- function(y, max_d) {
  sapply(0:max_d, function(d) if (d == 0) sd(y) else sd(diff(y, differences = d)))
}

# Differencing order: difference once more only while it clearly helps, i.e.
# the standard deviation falls by at least 40%. A small drop is not enough,
# because stationary AR series would then be over-differenced.
fc_choose_d <- function(y, max_d) {
  sds <- fc_diff_sd(y, max_d)
  d <- 0
  while (d < max_d && sds[d + 2] <= 0.6 * sds[d + 1] && sds[d + 1] > 0) d <- d + 1
  d
}

# Orders allowed for each model type
fc_bj_orders <- function(type, max_p, max_d, max_q) {
  grid <- expand.grid(p = 0:max_p, d = 0:max_d, q = 0:max_q)
  grid <- switch(type,
    AR = grid[grid$p >= 1 & grid$q == 0 & grid$d == 0, ],
    MA = grid[grid$p == 0 & grid$q >= 1 & grid$d == 0, ],
    ARMA = grid[grid$p >= 1 & grid$q >= 1 & grid$d == 0, ],
    ARIMA = grid
  )
  grid
}

# Fits every allowed order and keeps the model with the lowest AIC
fc_arima_auto <- function(y, type, max_p, max_d, max_q) {
  d <- if (type == "ARIMA") fc_choose_d(y, max_d) else 0
  orders <- fc_bj_orders(type, max_p, d, max_q)
  orders <- orders[orders$d == d, ]
  best <- NULL
  for (i in seq_len(nrow(orders))) {
    fit <- fc_arima_fit(y, orders$p[i], orders$d[i], orders$q[i])
    if (!is.null(fit) && is.finite(fit$aic) && (is.null(best) || fit$aic < best$fit$aic)) {
      best <- list(fit = fit, p = orders$p[i], d = orders$d[i], q = orders$q[i])
    }
  }
  best
}

fc_arima_result <- function(y, fit, d, h) {
  n <- length(y)
  fitted <- as.numeric(y - residuals(fit))
  if (d > 0) fitted[seq_len(d)] <- NA
  pred <- predict(fit, n.ahead = h)
  list(
    fitted = fitted,
    future = as.numeric(pred$pred),
    lower = as.numeric(pred$pred - 1.96 * pred$se),
    upper = as.numeric(pred$pred + 1.96 * pred$se)
  )
}

# ACF and PACF side by side, after differencing d times
fc_plot_acf <- function(y, d, max_lag) {
  x <- if (d > 0) diff(y, differences = d) else y
  lags <- min(max_lag, length(x) - 1)
  label <- if (d > 0) sprintf("(differenced %d time%s)", d, if (d > 1) "s" else "") else ""
  par(mfrow = c(1, 2))
  acf(x, lag.max = lags, main = paste("ACF", label))
  pacf(x, lag.max = lags, main = paste("PACF", label))
}

fc_coef_table <- function(fit) {
  est <- coef(fit)
  validate(need(length(est) > 0, "The model has no estimated coefficients."))
  se <- sqrt(diag(fit$var.coef))
  data.frame(
    Coefficient = names(est),
    Estimate = as.numeric(est),
    `Std. error` = as.numeric(se),
    `z value` = as.numeric(est / se),
    `p value` = as.numeric(2 * pnorm(-abs(est / se))),
    check.names = FALSE
  )
}


# ---------------------------------------------------------------------------
# Module
# ---------------------------------------------------------------------------

fc_bj_ui <- function(id, type) {
  ns <- NS(id)
  has_p <- type %in% c("AR", "ARMA", "ARIMA")
  has_q <- type %in% c("MA", "ARMA", "ARIMA")
  has_d <- type == "ARIMA"
  title <- switch(type,
    AR = "Autoregressive Model AR(p)",
    MA = "Moving Average Model MA(q)",
    ARMA = "ARMA(p, q) Model",
    ARIMA = "ARIMA(p, d, q) Model"
  )

  fc_method_layout(ns, tagList(
    h4(title),
    helpText("Use the ACF and PACF plots to identify the model orders.",
             "AR(p): PACF cuts off after lag p. MA(q): ACF cuts off after lag q."),
    radioButtons(ns("mode"), "Model orders:",
                 choices = c("Enter manually" = "manual", "Search best model (lowest AIC)" = "auto")),
    conditionalPanel(
      condition = "input.mode == 'manual'", ns = ns,
      if (has_p) numericInput(ns("p"), "AR order (p):", value = 1, min = if (type == "ARIMA") 0 else 1, max = 10),
      if (has_d) numericInput(ns("d"), "Differencing order (d):", value = 1, min = 0, max = 2),
      if (has_q) numericInput(ns("q"), "MA order (q):", value = 1, min = if (type == "ARIMA") 0 else 1, max = 10)
    ),
    conditionalPanel(
      condition = "input.mode == 'auto'", ns = ns,
      if (has_p) numericInput(ns("max_p"), "Largest p to try:", value = 3, min = 1, max = 5),
      if (has_d) numericInput(ns("max_d"), "Largest d to try:", value = 2, min = 0, max = 2),
      if (has_q) numericInput(ns("max_q"), "Largest q to try:", value = 3, min = 1, max = 5),
      if (has_d) helpText("The series is differenced again only if its standard deviation falls by at least 40%;",
                          "then p and q are chosen by the lowest AIC.")
    ),
    numericInput(ns("lags"), "Number of lags in ACF / PACF:", value = 12, min = 2, max = 50),
    fc_horizon_input(ns, value = 6)
  ), extra = tagList(
    h4("ACF and PACF"),
    plotOutput(ns("acf"), height = "300px"),
    h4("Parameter estimates"),
    tableOutput(ns("coef"))
  ))
}

fc_bj_server <- function(id, data, type) {
  moduleServer(id, function(input, output, session) {

    model <- reactive({
      y <- fc_require(data, min_n = 8)
      if (input$mode == "manual") {
        p <- if (type %in% c("AR", "ARMA", "ARIMA")) input$p else 0
        d <- if (type == "ARIMA") input$d else 0
        q <- if (type %in% c("MA", "ARMA", "ARIMA")) input$q else 0
        validate(need(!any(is.na(c(p, d, q))) && all(c(p, d, q) >= 0), "Enter non-negative orders."))
        fit <- fc_arima_fit(y, p, d, q)
        validate(need(!is.null(fit), "The model could not be fitted. Try other orders."))
        list(fit = fit, p = p, d = d, q = q, note = "manual")
      } else {
        max_p <- if (is.null(input$max_p)) 0 else input$max_p
        max_d <- if (is.null(input$max_d)) 0 else input$max_d
        max_q <- if (is.null(input$max_q)) 0 else input$max_q
        best <- fc_arima_auto(y, type, max_p, max_d, max_q)
        validate(need(!is.null(best), "No model could be fitted. Try other limits."))
        best$note <- "auto, lowest AIC"
        best
      }
    })

    res <- reactive({
      y <- fc_require(data, min_n = 8)
      m <- model()
      r <- fc_arima_result(y, m$fit, m$d, fc_horizon(input))
      lb_lag <- min(10, floor(length(y) / 4))
      lb <- Box.test(residuals(m$fit), lag = max(lb_lag, m$p + m$q + 1),
                     type = "Ljung-Box", fitdf = m$p + m$q)
      r$params <- fc_param_table(
        "Model" = sprintf("ARIMA(%d, %d, %d)", m$p, m$d, m$q),
        "Selection" = m$note,
        "AIC" = m$fit$aic,
        "Log-likelihood" = m$fit$loglik,
        "Residual variance (sigma^2)" = m$fit$sigma2,
        "Ljung-Box p-value (residuals)" = lb$p.value
      )
      r
    })

    output$acf <- renderPlot({
      y <- fc_require(data, min_n = 8)
      d <- if (type == "ARIMA") model()$d else 0
      fc_plot_acf(y, d, input$lags)
    })

    output$coef <- renderTable(fc_coef_table(model()$fit), digits = 4)

    fc_render_results(output, data, res, paste(type, "Model"))
  })
}


# ---------------------------------------------------------------------------
# Suggested Model page: tries all AR, MA, ARMA and ARIMA orders on the data and
# suggests one. Step 1 chooses d (fc_choose_d), step 2 fits all p and q for
# that d and ranks them by AIC.
# ---------------------------------------------------------------------------

# AR(p), MA(q), ARMA(p, q) or ARIMA(p, d, q), whichever is the simplest name
fc_model_name <- function(p, d, q) {
  if (d > 0) return(sprintf("ARIMA(%d, %d, %d)", p, d, q))
  if (p > 0 && q > 0) return(sprintf("ARMA(%d, %d)", p, q))
  if (p > 0) return(sprintf("AR(%d)", p))
  if (q > 0) return(sprintf("MA(%d)", q))
  "Constant mean"
}

fc_suggest <- function(y, max_p = 3, max_d = 2, max_q = 3) {
  d <- fc_choose_d(y, max_d)
  orders <- expand.grid(p = 0:max_p, q = 0:max_q)
  fits <- lapply(seq_len(nrow(orders)), function(i) fc_arima_fit(y, orders$p[i], d, orders$q[i]))
  ok <- vapply(fits, function(f) !is.null(f) && is.finite(f$aic), logical(1))
  if (!any(ok)) return(NULL)
  orders <- orders[ok, ]
  fits <- fits[ok]
  aic <- vapply(fits, function(f) f$aic, numeric(1))
  rank <- order(aic)
  err <- t(vapply(fits, function(f) fc_errors(y, fc_arima_result(y, f, d, 1)$fitted), numeric(3)))
  ranking <- data.frame(
    Rank = seq_along(rank),
    Model = mapply(fc_model_name, orders$p, d, orders$q)[rank],
    AIC = aic[rank],
    MAD = err[rank, "mad"],
    MSE = err[rank, "mse"],
    `MAPE (%)` = err[rank, "mape"],
    check.names = FALSE, row.names = NULL
  )
  list(fit = fits[[rank[1]]], p = orders$p[rank[1]], d = d, q = orders$q[rank[1]],
       name = ranking$Model[1], ranking = ranking,
       diff_table = data.frame(d = 0:max_d, `Standard deviation` = fc_diff_sd(y, max_d),
                               Chosen = ifelse(0:max_d == d, "<- chosen", ""), check.names = FALSE))
}

fc_suggest_ui <- function(id) {
  ns <- NS(id)
  fc_method_layout(ns, tagList(
    h4("Suggested Box-Jenkins Model"),
    helpText("The app tries AR, MA, ARMA and ARIMA models on your data and suggests one. You do not need to set anything."),
    helpText("1. The series is differenced (up to 2 times) only while this lowers its standard deviation by at least 40%. This gives d.",
             tags$br(), "2. All models with p and q from 0 to 3 are fitted for that d.",
             tags$br(), "3. The model with the lowest AIC is suggested."),
    fc_horizon_input(ns, value = 6)
  ), top = uiOutput(ns("suggestion")), extra = tagList(
    h4("Step 1: differencing order d"),
    tableOutput(ns("diff_table")),
    h4("Step 2: five best models (lowest AIC first)"),
    tableOutput(ns("ranking")),
    h4("ACF and PACF"),
    plotOutput(ns("acf"), height = "300px"),
    h4("Parameter estimates of the suggested model"),
    tableOutput(ns("coef"))
  ))
}

fc_suggest_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    best <- reactive({
      y <- fc_require(data, min_n = 10)
      validate(need(sd(y) > 0, "All values of the series are equal, so no model is needed."))
      b <- fc_suggest(y)
      validate(need(!is.null(b), "No Box-Jenkins model could be fitted to this series."))
      b
    })

    output$suggestion <- renderUI({
      b <- best()
      why <- if (b$d == 0) {
        "The series does not need differencing"
      } else {
        sprintf("The series is differenced %s to remove the trend", if (b$d == 1) "once" else "twice")
      }
      div(class = "alert alert-success", style = "font-size: 16px;",
          strong(paste0("Suggested model: ", b$name, ". ")),
          sprintf("%s, and this model has the lowest AIC (%.2f) of the %d models tried.",
                  why, b$fit$aic, nrow(b$ranking)))
    })

    res <- reactive({
      b <- best()
      r <- fc_arima_result(data()$y, b$fit, b$d, fc_horizon(input))
      r$params <- fc_param_table("Suggested model" = b$name, "p (AR order)" = b$p,
                                 "d (differencing)" = b$d, "q (MA order)" = b$q,
                                 "AIC" = b$fit$aic)
      r
    })

    output$diff_table <- renderTable(best()$diff_table, digits = 3)
    output$ranking <- renderTable(head(best()$ranking, 5), digits = 3)
    output$acf <- renderPlot(fc_plot_acf(data()$y, best()$d, 12))
    output$coef <- renderTable(fc_coef_table(best()$fit), digits = 4)

    fc_render_results(output, data, res, "Suggested Model")
  })
}
