# Inventory Planning - Production lot size (EPQ)
# For items made in the plant: production rate P > demand rate lambda.
# Lot size Q* = sqrt(2 K lambda / (h (1 - lambda / P))), uptime, downtime,
# maximum inventory and annual cost, plus a plot of the inventory level.

inv_epq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 4, inv_item_sidebar_ui(ns, epq = TRUE)),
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

# items: data frame from inv_items_build (Item, lambda, P, K, h, c).
# Production starts when the stock reaches 0 (no set-up lead time assumed).
inv_epq_calc <- function(items) {
  lam <- items$lambda; P <- items$P; K <- items$K; h <- items$h; cc <- items$c
  hp <- h * (1 - lam / P)
  Qx <- sqrt(2 * K * lam / hp)
  Q <- ceiling(Qx - 1e-9)
  data.frame(
    Item = items$Item, lambda = lam, P = P, c = cc, K = K, h = h, hp = hp,
    Q_exact = Qx, N_exact = lam / Qx, T_exact = Qx / lam,
    T1_exact = Qx / P, T2_exact = Qx / lam - Qx / P,
    Imax_exact = Qx * (1 - lam / P),
    Ord_exact = K * lam / Qx, Hold_exact = h * Qx * (1 - lam / P) / 2,
    Tot_exact = K * lam / Qx + h * Qx * (1 - lam / P) / 2,
    Q = Q, N = lam / Q, T = Q / lam, T1 = Q / P, T2 = Q / lam - Q / P,
    Imax = Q * (1 - lam / P),
    Ord = K * lam / Q, Hold = h * Q * (1 - lam / P) / 2,
    Tot = K * lam / Q + h * Q * (1 - lam / P) / 2,
    Purchase = cc * lam,
    stringsAsFactors = FALSE
  )
}

inv_epq_sentence <- function(r, wd, multi = FALSE) {
  u <- inv_pick_unit(min(r$T1, r$T2), wd)$unit
  s <- sprintf(paste0("Produce %s units per run (production takes %s, then the plant stops for %s); ",
                      "start a new run when the stock reaches 0, about every %s; the maximum inventory is %s units, ",
                      "at a total annual setup and holding cost of %s."),
               inv_int(r$Q), inv_time_label(r$T1, wd, u), inv_time_label(r$T2, wd, u),
               inv_time_label(r$T, wd, u), inv_int(ceiling(r$Imax - 1e-9)), inv_money(r$Tot))
  if (multi) s <- paste0(r$Item, ": ", s)
  s
}

inv_epq_results_table <- function(r, wd) {
  u <- inv_pick_unit(min(r$T1_exact, r$T2_exact), wd)$unit
  rows <- list(
    c("Lot size Q (units)", inv_dec(r$Q_exact), inv_int(r$Q)),
    c("Production runs per year", inv_dec(r$N_exact), inv_dec(r$N)),
    c("Cycle time (time between runs)", inv_time_label(r$T_exact, wd, u), inv_time_label(r$T, wd, u)),
    c("Uptime (production time per run)", inv_time_label(r$T1_exact, wd, u), inv_time_label(r$T1, wd, u)),
    c("Downtime (no production per cycle)", inv_time_label(r$T2_exact, wd, u), inv_time_label(r$T2, wd, u)),
    c("Maximum inventory (units)", inv_dec(r$Imax_exact), inv_int(ceiling(r$Imax - 1e-9))),
    c("Effective holding cost h(1 - lambda/P) per unit and year", inv_money(r$hp), inv_money(r$hp)),
    c("Annual setup cost", inv_money(r$Ord_exact), inv_money(r$Ord)),
    c("Annual holding cost", inv_money(r$Hold_exact), inv_money(r$Hold)),
    c("Total annual cost (setup + holding)", inv_money(r$Tot_exact), inv_money(r$Tot))
  )
  if (!is.na(r$c)) {
    rows <- c(rows, list(
      c("Annual production cost (not part of the lot-size trade-off)", inv_money(r$Purchase), inv_money(r$Purchase)),
      c("Total annual cost including production cost", inv_money(r$Tot_exact + r$Purchase),
        inv_money(r$Tot + r$Purchase))
    ))
  }
  m <- do.call(rbind, rows)
  data.frame(Measure = m[, 1], `Exact (unrounded)` = m[, 2], `Rounded policy` = m[, 3],
             check.names = FALSE, stringsAsFactors = FALSE)
}

inv_epq_export <- function(cc, tm) {
  u <- tm$demand_unit
  out <- data.frame(
    Item = cc$Item, `Annual demand` = cc$lambda, `Annual production rate` = cc$P,
    `Unit cost` = cc$c, `Setup cost K` = cc$K, `Holding cost h` = cc$h,
    `Lot size Q* (exact)` = cc$Q_exact, `Lot size Q (rounded up)` = cc$Q,
    `Runs per year` = cc$N,
    check.names = FALSE, stringsAsFactors = FALSE
  )
  out[[paste0("Cycle time (", u, "s)")]] <- cc$T * tm$ppy_d
  out[[paste0("Uptime (", u, "s)")]] <- cc$T1 * tm$ppy_d
  out[[paste0("Downtime (", u, "s)")]] <- cc$T2 * tm$ppy_d
  out$`Maximum inventory (rounded up)` <- ceiling(cc$Imax - 1e-9)
  out$`Setup cost per year` <- cc$Ord
  out$`Holding cost per year` <- cc$Hold
  out$`Total cost per year (rounded policy)` <- cc$Tot
  out$`Total cost per year (exact Q*)` <- cc$Tot_exact
  out$`Production cost per year` <- cc$Purchase
  out
}

inv_plot_epq <- function(r, wd, cycles = 4) {
  Q <- r$Q; T <- r$T; T1 <- r$T1; Imax <- r$Imax
  pu <- inv_pick_unit(min(T1, T - T1), wd)
  f <- pu$factor
  tt <- numeric(0); yy <- numeric(0)
  for (k in 0:(cycles - 1)) {
    tt <- c(tt, k * T, k * T + T1)
    yy <- c(yy, 0, Imax)
  }
  tt <- c(tt, cycles * T); yy <- c(yy, 0)
  top <- Imax * 1.3
  plot(NA, xlim = c(0, cycles * T * f), ylim = c(0, top),
       xlab = paste0("Time (", pu$unit, "s)"), ylab = "Inventory on hand (units)",
       main = "Inventory level over time (rounded policy)")
  for (k in 0:(cycles - 1)) {
    rect(k * T * f, 0, (k * T + T1) * f, top, col = adjustcolor("#2ca02c", 0.12), border = NA)
  }
  grid()
  lines(tt * f, yy, lwd = 2, col = "#1f77b4")
  abline(h = Imax, col = "#d62728", lty = 2)
  text(cycles * T * f, Imax, labels = paste0("max = ", inv_int(ceiling(Imax - 1e-9))),
       adj = c(1, -0.5), col = "#d62728", cex = 0.9)
  legend("top", horiz = TRUE, bty = "n", cex = 0.85,
         legend = c("Inventory on hand", "Maximum inventory", "Production running"),
         col = c("#1f77b4", "#d62728", adjustcolor("#2ca02c", 0.35)),
         lty = c(1, 2, NA), lwd = c(2, 1, NA), pch = c(NA, NA, 15), pt.cex = 2)
}

inv_epq_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    time <- inv_time_server(input, output, lead_time = FALSE)
    filedata <- inv_file_server("file")
    items <- inv_items_build(input, filedata, time, epq = TRUE)

    calc <- reactive({
      it <- items()
      inv_stop_if_errors(it)
      inv_epq_calc(it$items)
    })
    sel <- reactive(inv_pick_row(input, calc()))

    output$alerts <- renderUI({
      it <- items()
      inv_alerts_ui(it$errors, it$warnings)
    })
    output$item_ui <- inv_item_selector(session, input, calc)

    output$summary <- renderUI({
      inv_summary_box(inv_epq_sentence(sel(), time()$wd, multi = nrow(calc()) > 1))
    })
    output$plot <- renderPlot(inv_plot_epq(sel(), time()$wd))
    output$results <- renderTable(inv_epq_results_table(sel(), time()$wd), align = "lrr")
    output$policy <- renderTable(inv_format_table(inv_epq_export(calc(), time())))

    inv_download_server(output, "dl", "epq_policy", function() inv_epq_export(calc(), time()))
  })
}
