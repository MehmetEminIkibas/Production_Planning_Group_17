# Inventory Planning - All-units quantity discount
# The user enters the price breaks as an editable table (any number of ranges).
# For every price the app shows the EOQ, whether it is realizable, the candidate
# order quantity and the total annual cost including the purchase cost, then
# selects the best order quantity and plots the cost curves of all prices.

inv_discount_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      numericInput(ns("demand"), "Demand (units per time unit):", value = 20, min = 0),
      numericInput(ns("K"), "Order cost per order K ($):", value = 50, min = 0),
      radioButtons(ns("hold_mode"), "Holding cost:",
                   choices = c("Interest rate x unit price  (h = I x c)" = "I",
                               "Enter h directly ($ per unit per year, same for all prices)" = "h")),
      conditionalPanel(
        condition = "input.hold_mode == 'I'", ns = ns,
        numericInput(ns("I"), "Interest rate I (fraction per year, e.g. 0.20):",
                     value = 0.20, min = 0, step = 0.01)
      ),
      conditionalPanel(
        condition = "input.hold_mode == 'h'", ns = ns,
        numericInput(ns("h"), "Holding cost h ($ per unit per year):", value = 2, min = 0)
      ),
      numericInput(ns("lead"), "Lead time (in the lead time unit):", value = 2, min = 0),
      inv_time_ui(ns, lead_time = TRUE, demand_unit = "week", lt_unit = "week"),
      wellPanel(
        h4("Price breaks"),
        helpText("The whole order is bought at the price of the range its quantity falls into.",
                 "Minimum quantities must be in increasing order."),
        uiOutput(ns("breaks_ui")),
        actionButton(ns("add_row"), "Add range", class = "btn-sm"),
        actionButton(ns("del_row"), "Remove last range", class = "btn-sm"),
        br(), br(),
        fileInput(ns("breaks_file"), "Or load the price breaks from a file (columns MinQty, Price):",
                  accept = c(".csv", ".txt", ".xlsx", ".xls"))
      )
    ),
    mainPanel(
      width = 8,
      uiOutput(ns("alerts")),
      uiOutput(ns("summary")),
      plotOutput(ns("plot"), height = "400px"),
      h4("Selected policy"),
      tableOutput(ns("policy")),
      inv_download_ui(ns, "dl_policy", "Download policy"),
      h4("Results for each price"),
      inv_download_ui(ns, "dl_prices", "Download price table"),
      br(), br(),
      tableOutput(ns("prices"))
    )
  )
}

# lambda: units/year, K: order cost, tau: lead time in years,
# br: data frame (MinQty, Price). Returns list(calc, best, R, n).
inv_discount_calc <- function(lambda, K, tau, br, hold_mode, I, h) {
  m <- nrow(br)
  lo <- br$MinQty
  hi <- c(lo[-1], Inf)
  pr <- br$Price
  hj <- if (hold_mode == "I") I * pr else rep(h, m)
  eoq <- sqrt(2 * K * lambda / hj)
  real <- eoq >= lo & eoq < hi
  cand <- ifelse(real, eoq, ifelse(eoq < lo, lo, NA_real_))
  qc <- ceiling(cand - 1e-9)
  # a rounded-up quantity must stay inside its own price range
  over <- !is.na(qc) & is.finite(hi) & qc >= hi
  qc[over] <- ceiling(hi[over] - 1e-9) - 1
  qc[!is.na(qc) & qc < lo - 1e-9] <- NA
  ord <- K * lambda / qc
  hold <- hj * qc / 2
  purch <- pr * lambda
  tot <- ord + hold + purch
  calc <- data.frame(Range = seq_len(m), lo = lo, hi = hi, price = pr, h = hj, eoq = eoq,
                     realizable = real, Qc = qc, Ord = ord, Hold = hold, Purchase = purch,
                     Tot = tot, stringsAsFactors = FALSE)
  best <- which.min(tot)
  rr <- inv_reorder(lambda, qc[best], tau)
  list(calc = calc, best = best, R = ceiling(rr$R - 1e-9), n = rr$n,
       lambda = lambda, K = K, tau = tau)
}

inv_discount_range_label <- function(lo, hi) {
  ifelse(is.finite(hi),
         paste0(inv_int(lo), " to ", inv_int(ceiling(hi - 1e-9) - 1)),
         paste0(inv_int(lo), " and more"))
}

# Table with one row per price (numeric, used for display and download)
inv_discount_price_table <- function(res) {
  d <- res$calc
  data.frame(
    Range = d$Range,
    `Quantity range` = inv_discount_range_label(d$lo, d$hi),
    `Unit price` = d$price,
    `Holding cost h` = d$h,
    EOQ = d$eoq,
    Realizable = ifelse(d$realizable, "Yes", "No"),
    `Candidate order quantity (rounded up)` = d$Qc,
    `Ordering cost per year` = d$Ord,
    `Holding cost per year` = d$Hold,
    `Purchase cost per year` = d$Purchase,
    `Total annual cost` = d$Tot,
    Selected = ifelse(seq_len(nrow(d)) == res$best, "<- best", ""),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

inv_discount_policy <- function(res) {
  d <- res$calc[res$best, ]
  list(Q = d$Qc, price = d$price, N = res$lambda / d$Qc, T = d$Qc / res$lambda,
       R = res$R, n = res$n, Ord = d$Ord, Hold = d$Hold, Purchase = d$Purchase,
       Tot = d$Tot, range = inv_discount_range_label(d$lo, d$hi), index = d$Range)
}

inv_discount_sentence <- function(p, wd) {
  s <- sprintf("Order %s units at %s per unit (price range %d, quantities %s) when the stock falls to %s units; this happens about every %s",
               inv_int(p$Q), inv_money(p$price), p$index, p$range, inv_int(p$R), inv_time_label(p$T, wd))
  if (p$n >= 1) {
    s <- paste0(s, sprintf(" (the lead time is longer than the cycle time, so %d %s already on the way at that moment)",
                           p$n, if (p$n == 1) "order is" else "orders are"))
  }
  paste0(s, sprintf(", at a total annual cost of %s including the purchase cost.", inv_money(p$Tot)))
}

inv_discount_policy_table <- function(p, wd) {
  m <- rbind(
    c("Order quantity Q (units)", inv_int(p$Q)),
    c("Unit price", inv_money(p$price)),
    c("Orders per year", inv_dec(p$N)),
    c("Time between orders", inv_time_label(p$T, wd)),
    c("Reorder point R (stock on hand when ordering)", inv_int(p$R)),
    c("Orders already on the way when ordering", inv_int(p$n)),
    c("Annual ordering cost", inv_money(p$Ord)),
    c("Annual holding cost", inv_money(p$Hold)),
    c("Annual purchase cost", inv_money(p$Purchase)),
    c("Total annual cost", inv_money(p$Tot))
  )
  data.frame(Measure = m[, 1], Value = m[, 2], stringsAsFactors = FALSE)
}

inv_discount_policy_export <- function(p, tm) {
  out <- data.frame(`Order quantity Q` = p$Q, `Unit price` = p$price,
                    `Orders per year` = p$N, check.names = FALSE)
  out[[paste0("Time between orders (", tm$demand_unit, "s)")]] <- p$T * tm$ppy_d
  out$`Reorder point R` <- p$R
  out$`Orders on the way` <- p$n
  out$`Ordering cost per year` <- p$Ord
  out$`Holding cost per year` <- p$Hold
  out$`Purchase cost per year` <- p$Purchase
  out$`Total annual cost` <- p$Tot
  out
}

# Cost curves of all prices (bold = valid range of the price, dotted = outside)
inv_plot_discount <- function(res) {
  d <- res$calc
  m <- nrow(d)
  lam <- res$lambda; K <- res$K
  cols <- grDevices::hcl.colors(max(m, 3), "Dark 3")[seq_len(m)]
  cand <- d$Qc[!is.na(d$Qc)]
  qmax <- 1.4 * max(c(cand, d$lo[m], 1))
  qmin <- max(1, 0.3 * min(d$eoq))
  if (qmax < qmin * 3) qmax <- qmin * 3
  q <- seq(qmin, qmax, length.out = 400)
  cost <- function(j) K * lam / q + d$h[j] * q / 2 + d$price[j] * lam
  valid <- function(j) q >= d$lo[j] & q < d$hi[j]
  valid_costs <- unlist(lapply(seq_len(m), function(j) cost(j)[valid(j)]))
  yr <- range(c(valid_costs, d$Tot), na.rm = TRUE)
  pad <- diff(yr) * 0.08 + 1e-9
  plot(NA, xlim = c(qmin, qmax), ylim = c(yr[1] - pad, yr[2] + pad),
       xlab = "Order quantity Q", ylab = "Total annual cost ($, including purchase cost)",
       main = "Cost curves of all prices")
  grid()
  if (m > 1) abline(v = d$lo[-1], col = "grey75", lty = 2)
  for (j in seq_len(m)) {
    lines(q, cost(j), col = cols[j], lty = 3)
    ok <- valid(j)
    if (any(ok)) lines(q[ok], cost(j)[ok], col = cols[j], lwd = 3)
  }
  has <- !is.na(d$Qc)
  points(d$Qc[has], d$Tot[has], pch = 16, col = cols[has], cex = 1.3)
  b <- res$best
  points(d$Qc[b], d$Tot[b], pch = 8, cex = 2.2, lwd = 2)
  text(d$Qc[b], d$Tot[b], labels = paste0("best: Q = ", inv_int(d$Qc[b])), pos = 3, cex = 0.9, offset = 1)
  legend("topright", bty = "n", cex = 0.85, lwd = 3, col = cols,
         legend = paste0(inv_money(d$price), " (Q ", inv_discount_range_label(d$lo, d$hi), ")"))
}

inv_discount_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    time <- inv_time_server(input, output, lead_time = TRUE)

    # ---- editable price break table ------------------------------------
    init <- reactiveVal(data.frame(MinQty = c(0, 100, 300, 600),
                                   Price = c(10, 9.5, 9.2, 9)))

    breaks <- reactive({
      df <- init()
      n <- nrow(df)
      val <- function(prefix, i, default) {
        v <- input[[paste0(prefix, i)]]
        if (is.null(v)) default else as.numeric(v)
      }
      data.frame(MinQty = vapply(seq_len(n), function(i) val("lo_", i, df$MinQty[i]), numeric(1)),
                 Price = vapply(seq_len(n), function(i) val("pr_", i, df$Price[i]), numeric(1)))
    })

    output$breaks_ui <- renderUI({
      df <- init()
      tagList(
        fluidRow(column(6, strong("Minimum quantity")), column(6, strong("Unit price ($)"))),
        lapply(seq_len(nrow(df)), function(i) {
          fluidRow(
            column(6, numericInput(session$ns(paste0("lo_", i)), NULL, value = df$MinQty[i], min = 0)),
            column(6, numericInput(session$ns(paste0("pr_", i)), NULL, value = df$Price[i], min = 0))
          )
        })
      )
    })

    observeEvent(input$add_row, {
      cur <- breaks()
      last <- nrow(cur)
      l <- cur$MinQty[last]
      p <- cur$Price[last]
      new_lo <- if (is.finite(l) && l > 0) l * 2 else 100
      new_p <- if (is.finite(p)) round(p * 0.97, 2) else NA_real_
      init(rbind(cur, data.frame(MinQty = new_lo, Price = new_p)))
    })

    observeEvent(input$del_row, {
      cur <- breaks()
      if (nrow(cur) > 1) init(cur[-nrow(cur), , drop = FALSE])
    })

    observeEvent(input$breaks_file, {
      f <- input$breaks_file
      res <- inv_read_table(f$datapath, tolower(tools::file_ext(f$name)))
      if (!is.null(res$error)) {
        showNotification(res$error, type = "error")
        return()
      }
      map <- inv_map_cols(res$data, c("qty", "price"))
      miss <- c("qty", "price")[is.na(unlist(map[c("qty", "price")]))]
      if (length(miss) > 0) {
        showNotification(paste(inv_missing_cols_msg(miss), collapse = " "), type = "error")
        return()
      }
      init(data.frame(MinQty = inv_to_num(res$data[[map$qty]]),
                      Price = inv_to_num(res$data[[map$price]])))
    })

    # ---- input checks -----------------------------------------------------
    checks <- reactive({
      tm <- time()
      errors <- tm$errors
      warnings <- character(0)
      num <- function(x) if (is.null(x) || length(x) == 0) NA_real_ else as.numeric(x)
      hold_mode <- if (is.null(input$hold_mode)) "I" else input$hold_mode
      errors <- c(errors,
                  inv_check_col(num(input$demand), "Demand"),
                  inv_check_col(num(input$K), "Order cost K"),
                  inv_check_col(num(input$lead), "Lead time", positive = FALSE))
      if (hold_mode == "h") {
        errors <- c(errors, inv_check_col(num(input$h), "Holding cost h"))
      } else {
        errors <- c(errors, inv_check_col(num(input$I), "Interest rate I"))
        if (!is.na(num(input$I)) && num(input$I) > 1) {
          errors <- c(errors, "Interest rate I must be a fraction of the unit price per year (e.g. 0.20 for 20%).")
        }
      }
      br <- breaks()
      if (anyNA(br)) {
        errors <- c(errors, "Price breaks: every minimum quantity and every unit price must be filled in with a number.")
      } else {
        if (any(br$MinQty < 0)) errors <- c(errors, "Price breaks: minimum quantities cannot be negative.")
        if (any(br$Price <= 0)) errors <- c(errors, "Price breaks: unit prices must be positive.")
        bad <- which(diff(br$MinQty) <= 0) + 1
        if (length(bad) > 0) {
          errors <- c(errors, sprintf("Price breaks must be in increasing order of quantity (check %s).", inv_rows(bad)))
        }
        if (length(errors) == 0) {
          if (any(diff(br$Price) > 0)) {
            warnings <- c(warnings, "A unit price is higher than the price of the previous range. All-units discounts normally get cheaper with larger orders, so check the table.")
          }
          if (br$MinQty[1] > 1) {
            warnings <- c(warnings, sprintf("The first range starts at %s units, so smaller orders are not allowed.", inv_int(br$MinQty[1])))
          }
        }
      }
      list(errors = errors, warnings = warnings)
    })

    result <- reactive({
      chk <- checks()
      inv_stop_if_errors(chk)
      tm <- time()
      hold_mode <- input$hold_mode
      inv_discount_calc(lambda = input$demand * tm$ppy_d, K = input$K, tau = input$lead / tm$ppy_l,
                        br = breaks(), hold_mode = hold_mode,
                        I = if (hold_mode == "I") input$I else NA_real_,
                        h = if (hold_mode == "h") input$h else NA_real_)
    })

    output$alerts <- renderUI({
      chk <- checks()
      inv_alerts_ui(chk$errors, chk$warnings)
    })
    output$summary <- renderUI({
      inv_summary_box(inv_discount_sentence(inv_discount_policy(result()), time()$wd))
    })
    output$plot <- renderPlot(inv_plot_discount(result()))
    output$policy <- renderTable(inv_discount_policy_table(inv_discount_policy(result()), time()$wd),
                                 align = "lr")
    output$prices <- renderTable(inv_format_table(inv_discount_price_table(result())))

    inv_download_server(output, "dl_prices", "discount_price_table",
                        function() inv_discount_price_table(result()))
    inv_download_server(output, "dl_policy", "discount_policy",
                        function() inv_discount_policy_export(inv_discount_policy(result()), time()))
  })
}
