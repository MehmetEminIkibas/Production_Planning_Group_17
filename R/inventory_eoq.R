# Inventory Planning - EOQ and reorder point
# Q* = sqrt(2 K lambda / h), orders per year, time between orders, annual
# ordering / holding / total cost, reorder point R = lambda * tau (also when the
# lead time is longer than the cycle time) and a plot of the inventory level.

inv_eoq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 4, inv_item_sidebar_ui(ns, epq = FALSE)),
    mainPanel(
      width = 8,
      uiOutput(ns("alerts")),
      uiOutput(ns("item_ui")),
      uiOutput(ns("summary")),
      plotOutput(ns("plot"), height = "380px"),
      h4("Results"),
      tableOutput(ns("results")),
      h4("Policy table (all items)"),
      inv_download_ui(ns, "dl", "Download policy table"),
      br(), br(),
      tableOutput(ns("policy"))
    )
  )
}

# items: data frame from inv_items_build (Item, lambda, K, h, c, tau).
# Returns one row per item with the exact (Q*) and the rounded-up policy.
inv_eoq_calc <- function(items) {
  lam <- items$lambda; K <- items$K; h <- items$h; tau <- items$tau; cc <- items$c
  Qx <- sqrt(2 * K * lam / h)
  Q <- ceiling(Qx - 1e-9)
  rx <- inv_reorder(lam, Qx, tau)
  rr <- inv_reorder(lam, Q, tau)
  data.frame(
    Item = items$Item, lambda = lam, c = cc, K = K, h = h, tau = tau,
    Q_exact = Qx, N_exact = lam / Qx, T_exact = Qx / lam,
    Ord_exact = K * lam / Qx, Hold_exact = h * Qx / 2,
    Tot_exact = K * lam / Qx + h * Qx / 2,
    R_exact = rx$R, n_exact = rx$n,
    Q = Q, N = lam / Q, T = Q / lam,
    Ord = K * lam / Q, Hold = h * Q / 2, Tot = K * lam / Q + h * Q / 2,
    R = ceiling(rr$R - 1e-9), n = rr$n, RP = ceiling(rr$RP - 1e-9),
    Purchase = cc * lam,
    stringsAsFactors = FALSE
  )
}

inv_eoq_sentence <- function(r, wd, multi = FALSE) {
  s <- sprintf("Order %s units when the stock falls to %s units; this happens about every %s",
               inv_int(r$Q), inv_int(r$R), inv_time_label(r$T, wd))
  if (r$n >= 1) {
    s <- paste0(s, sprintf(" (the lead time is longer than the cycle time, so %d %s already on the way at that moment)",
                           r$n, if (r$n == 1) "order is" else "orders are"))
  }
  s <- paste0(s, sprintf(", at a total annual ordering and holding cost of %s.", inv_money(r$Tot)))
  if (multi) s <- paste0(r$Item, ": ", s)
  s
}

inv_eoq_results_table <- function(r, wd) {
  u <- inv_pick_unit(r$T_exact, wd)$unit
  rows <- list(
    c("Order quantity Q (units)", inv_dec(r$Q_exact), inv_int(r$Q)),
    c("Orders per year", inv_dec(r$N_exact), inv_dec(r$N)),
    c("Time between orders", inv_time_label(r$T_exact, wd, u), inv_time_label(r$T, wd, u)),
    c("Annual ordering cost", inv_money(r$Ord_exact), inv_money(r$Ord)),
    c("Annual holding cost", inv_money(r$Hold_exact), inv_money(r$Hold)),
    c("Total annual cost (ordering + holding)", inv_money(r$Tot_exact), inv_money(r$Tot)),
    c("Lead time", inv_time_label(r$tau, wd, u), inv_time_label(r$tau, wd, u)),
    c("Reorder point R (stock on hand when ordering)", inv_dec(r$R_exact), inv_int(r$R)),
    c("Orders already on the way when ordering", inv_int(r$n_exact), inv_int(r$n)),
    c("Reorder level for the inventory position (on hand + on order)",
      inv_dec(r$lambda * r$tau), inv_int(r$RP))
  )
  if (!is.na(r$c)) {
    rows <- c(rows, list(
      c("Annual purchase cost (not part of the EOQ trade-off)", inv_money(r$Purchase), inv_money(r$Purchase)),
      c("Total annual cost including purchase cost", inv_money(r$Tot_exact + r$Purchase),
        inv_money(r$Tot + r$Purchase))
    ))
  }
  m <- do.call(rbind, rows)
  data.frame(Measure = m[, 1], `Exact (unrounded)` = m[, 2], `Rounded policy` = m[, 3],
             check.names = FALSE, stringsAsFactors = FALSE)
}

# Numeric policy table used for display and download
inv_eoq_export <- function(cc, tm) {
  out <- data.frame(
    Item = cc$Item,
    `Annual demand` = cc$lambda,
    `Unit cost` = cc$c,
    `Order cost K` = cc$K,
    `Holding cost h` = cc$h,
    check.names = FALSE, stringsAsFactors = FALSE
  )
  out[[paste0("Lead time (", tm$lt_unit, "s)")]] <- cc$tau * tm$ppy_l
  out$`Q* (exact)` <- cc$Q_exact
  out$`Order quantity Q (rounded up)` <- cc$Q
  out$`Orders per year` <- cc$N
  out[[paste0("Time between orders (", tm$demand_unit, "s)")]] <- cc$T * tm$ppy_d
  out$`Reorder point R (rounded up)` <- cc$R
  out$`Orders on the way` <- cc$n
  out$`Ordering cost per year` <- cc$Ord
  out$`Holding cost per year` <- cc$Hold
  out$`Total cost per year (rounded policy)` <- cc$Tot
  out$`Total cost per year (exact Q*)` <- cc$Tot_exact
  out$`Purchase cost per year` <- cc$Purchase
  out
}

# Sawtooth plot of the inventory level (rounded policy)
inv_plot_eoq <- function(r, wd, cycles = 4) {
  Q <- r$Q; lam <- r$lambda; T <- r$T; tau <- r$tau; R <- r$R
  pu <- inv_pick_unit(T, wd)
  f <- pu$factor
  tend <- cycles * T
  tt <- as.vector(rbind((0:(cycles - 1)) * T, (1:cycles) * T))
  yy <- rep(c(Q, 0), cycles)
  plot(NA, xlim = c(0, tend * f), ylim = c(0, Q * 1.3),
       xlab = paste0("Time (", pu$unit, "s)"), ylab = "Inventory on hand (units)",
       main = "Inventory level over time (rounded policy)")
  grid()
  lines(tt * f, yy, lwd = 2, col = "#1f77b4")
  abline(h = R, col = "#d62728", lty = 2)
  text(tend * f, R, labels = paste0("R = ", inv_int(R)), adj = c(1, -0.5), col = "#d62728", cex = 0.9)
  placed <- (0:(cycles - 1)) * T + (Q - R) / lam
  received <- (1:cycles) * T
  points(placed * f, rep(R, cycles), pch = 25, bg = "#d62728", col = "#d62728", cex = 1.4)
  points(received * f, rep(0, cycles), pch = 24, bg = "#2ca02c", col = "#2ca02c", cex = 1.4)
  if (tau > 0) {
    k <- which(placed + tau <= tend + 1e-9)[1]
    if (!is.na(k)) {
      y0 <- Q * 1.12
      arrows(placed[k] * f, y0, (placed[k] + tau) * f, y0, code = 3, length = 0.08, col = "grey30")
      text((placed[k] + tau / 2) * f, y0, labels = paste0("lead time = ", inv_time_label(tau, wd, pu$unit)),
           pos = 3, cex = 0.85, col = "grey30")
    }
  }
  legend("top", horiz = TRUE, bty = "n", cex = 0.85,
         legend = c("Inventory on hand", "Reorder point R", "Order placed", "Order received"),
         col = c("#1f77b4", "#d62728", "#d62728", "#2ca02c"),
         lty = c(1, 2, NA, NA), lwd = c(2, 1, NA, NA),
         pch = c(NA, NA, 25, 24), pt.bg = c(NA, NA, "#d62728", "#2ca02c"))
}

inv_eoq_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    time <- inv_time_server(input, output, lead_time = TRUE)
    filedata <- inv_file_server("file")
    items <- inv_items_build(input, filedata, time, epq = FALSE)

    calc <- reactive({
      it <- items()
      inv_stop_if_errors(it)
      inv_eoq_calc(it$items)
    })
    sel <- reactive(inv_pick_row(input, calc()))

    output$alerts <- renderUI({
      it <- items()
      inv_alerts_ui(it$errors, it$warnings)
    })
    output$item_ui <- inv_item_selector(session, input, calc)

    output$summary <- renderUI({
      inv_summary_box(inv_eoq_sentence(sel(), time()$wd, multi = nrow(calc()) > 1))
    })
    output$plot <- renderPlot(inv_plot_eoq(sel(), time()$wd))
    output$results <- renderTable(inv_eoq_results_table(sel(), time()$wd), align = "lrr")
    output$policy <- renderTable(inv_format_table(inv_eoq_export(calc(), time())))

    inv_download_server(output, "dl", "eoq_policy", function() inv_eoq_export(calc(), time()))
  })
}
