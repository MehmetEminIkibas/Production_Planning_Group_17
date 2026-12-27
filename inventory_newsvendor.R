# Inventory Planning - Single period model (Newsvendor)
# Unit cost c, selling price p, salvage value s and an optional penalty cost for
# a lost customer. Demand is normal (mean, standard deviation) or a discrete
# table (typed or uploaded). Shows co, cu, the critical ratio and Q*, and how
# many units to order when there is starting inventory u.

inv_newsvendor_ui <- function(id) {
  ns <- NS(id)
  default_table <- paste("Demand, Probability", "80, 0.10", "90, 0.20", "100, 0.30",
                         "110, 0.25", "120, 0.15", sep = "\n")
  sidebarLayout(
    sidebarPanel(
      width = 4,
      h4("Costs"),
      numericInput(ns("c"), "Unit cost c ($):", value = 7, min = 0),
      numericInput(ns("p"), "Selling price p ($):", value = 15, min = 0),
      numericInput(ns("s"), "Salvage value s ($ per leftover unit):", value = 3, min = 0),
      numericInput(ns("pen"), "Penalty cost for a lost customer (optional, $ per unit):", value = 0, min = 0),
      numericInput(ns("u"), "Starting inventory u (units):", value = 0, min = 0),
      h4("Demand"),
      radioButtons(ns("dist"), "Distribution of demand:",
                   choices = c("Normal" = "normal", "Discrete table" = "discrete")),
      conditionalPanel(
        condition = "input.dist == 'normal'", ns = ns,
        numericInput(ns("mu"), "Mean demand:", value = 100, min = 0),
        numericInput(ns("sd"), "Standard deviation of demand:", value = 25, min = 0)
      ),
      conditionalPanel(
        condition = "input.dist == 'discrete'", ns = ns,
        radioButtons(ns("table_source"), "Demand table:",
                     choices = c("Type the table" = "text", "Upload a file" = "file"), inline = TRUE),
        conditionalPanel(
          condition = "input.table_source == 'text'", ns = ns,
          textAreaInput(ns("table_text"), "One line per demand value: demand, probability",
                        value = default_table, rows = 8)
        ),
        conditionalPanel(
          condition = "input.table_source == 'file'", ns = ns,
          inv_file_ui(ns("file"), "Upload demand table (CSV or Excel):"),
          helpText("Columns: Demand, Probability.")
        ),
        checkboxInput(ns("normalize"),
                      "The second column holds frequencies: divide them by their sum", value = FALSE)
      )
    ),
    mainPanel(
      width = 8,
      uiOutput(ns("alerts")),
      uiOutput(ns("summary")),
      plotOutput(ns("plot"), height = "360px"),
      h4("Costs and critical ratio"),
      tableOutput(ns("params")),
      h4("Order quantity and expected results"),
      inv_download_ui(ns, "dl", "Download results"),
      br(), br(),
      tableOutput(ns("results"))
    )
  )
}

# Reads "demand, probability" lines (comma, semicolon, tab or space separated)
inv_nv_parse_text <- function(txt) {
  if (is.null(txt)) txt <- ""
  lines <- trimws(unlist(strsplit(txt, "\r?\n")))
  lines <- lines[lines != ""]
  if (length(lines) == 0) return(list(data = NULL, error = "The demand table is empty."))
  semi <- grepl(";", txt, fixed = TRUE)
  pieces <- lapply(lines, function(l) {
    x <- strsplit(l, if (semi) "[;\t]+" else "[,\t ]+")[[1]]
    x <- trimws(x)
    x[x != ""]
  })
  vals <- lapply(pieces, function(x) vapply(x, inv_to_num, numeric(1)))
  header <- length(vals[[1]]) >= 1 && anyNA(vals[[1]])
  first <- if (header) 2 else 1
  vals <- vals[seq(first, length(vals))]
  if (length(vals) == 0) return(list(data = NULL, error = "The demand table has no data lines."))
  bad <- which(vapply(vals, function(v) length(v) != 2 || anyNA(v), logical(1)))
  if (length(bad) > 0) {
    return(list(data = NULL, error = sprintf(
      "Demand table: every line needs a demand and a probability, both numbers (check %s).",
      inv_rows(bad + first - 1))))
  }
  m <- do.call(rbind, vals)
  list(data = data.frame(d = m[, 1], p = m[, 2]), error = NULL)
}

# Normal or discrete demand model: returns functions of the order quantity
inv_nv_model <- function(dist) {
  if (dist$type == "normal") {
    mu <- dist$mu; sd <- dist$sd
    under <- function(q) {            # E[(D - q)+]
      z <- (q - mu) / sd
      sd * (dnorm(z) - z * (1 - pnorm(z)))
    }
    list(mean = mu, cdf = function(q) pnorm((q - mu) / sd), under = under,
         over = function(q) q - mu + under(q),
         quantile = function(cr) mu + qnorm(cr) * sd)
  } else {
    d <- dist$d; pr <- dist$p
    each <- function(f) function(q) vapply(q, f, numeric(1))
    list(mean = sum(d * pr),
         cdf = each(function(x) sum(pr[d <= x + 1e-9])),
         under = each(function(x) sum(pr * pmax(d - x, 0))),
         over = each(function(x) sum(pr * pmax(x - d, 0))),
         quantile = function(cr) d[which(cumsum(pr) >= cr - 1e-9)[1]])
  }
}

inv_nv_calc <- function(cc, p, s, pen, u, dist) {
  cu <- p - cc + pen
  co <- cc - s
  cr <- cu / (cu + co)
  mod <- inv_nv_model(dist)
  Qx <- max(0, mod$quantile(cr))
  Q <- max(0, ceiling(Qx - 1e-9))
  G <- function(q) co * mod$over(q) + cu * mod$under(q)
  profit <- function(q) (p - cc) * mod$mean - G(q)
  at <- function(q) list(
    Q = q, cdf = mod$cdf(q), stockout = 1 - mod$cdf(q),
    left = mod$over(q), lost = mod$under(q), sold = mod$mean - mod$under(q),
    G = G(q), profit = profit(q))
  list(cu = cu, co = co, cr = cr, mean = mod$mean, dist = dist, mod = mod,
       Qx = Qx, Q = Q, ex = at(Qx), rd = at(Q), u = u, G = G, profit = profit,
       z = if (dist$type == "normal") qnorm(cr) else NA_real_)
}

inv_nv_sentence <- function(r) {
  cr <- sprintf("critical ratio %s", inv_dec(r$cr, 3))
  if (r$u <= 0) {
    sprintf("Order %s units (%s), which gives an expected profit of %s.",
            inv_int(r$Q), cr, inv_money(r$rd$profit))
  } else if (r$u >= r$Q) {
    sprintf("Do not order: the %s units on hand already reach the best stocking level of %s units (%s).",
            inv_int(r$u), inv_int(r$Q), cr)
  } else {
    sprintf("With %s units on hand, order %s units to bring the stock up to %s units (%s); the expected profit is %s.",
            inv_int(r$u), inv_int(r$Q - r$u), inv_int(r$Q), cr, inv_money(r$rd$profit))
  }
}

inv_nv_params_table <- function(r) {
  rows <- list(
    c("Overage cost co = c - s (loss per leftover unit)", inv_money(r$co)),
    c("Underage cost cu = p - c + penalty (loss per unit of lost demand)", inv_money(r$cu)),
    c("Critical ratio cu / (cu + co)", inv_dec(r$cr, 4)),
    c("Expected demand", inv_dec(r$mean))
  )
  if (r$dist$type == "normal") {
    rows <- c(rows, list(
      c("Standard deviation of demand", inv_dec(r$dist$sd)),
      c("z value for the critical ratio", inv_dec(r$z, 4))
    ))
  }
  m <- do.call(rbind, rows)
  data.frame(Measure = m[, 1], Value = m[, 2], stringsAsFactors = FALSE)
}

# Numeric results table (Measure, Exact Q*, Rounded policy, kind)
inv_nv_results <- function(r) {
  ss_x <- r$Qx - r$mean
  rows <- list(
    list("Order-up-to quantity Q (units)", r$Qx, r$Q, "qty"),
    list("Safety stock (Q - expected demand)", ss_x, ceiling(ss_x - 1e-9), "qty"),
    list("Probability that demand is fully met, P(D <= Q)", r$ex$cdf, r$rd$cdf, "prob"),
    list("Probability of a stock-out, P(D > Q)", r$ex$stockout, r$rd$stockout, "prob"),
    list("Expected units sold", r$ex$sold, r$rd$sold, "exp"),
    list("Expected leftover units", r$ex$left, r$rd$left, "exp"),
    list("Expected lost sales (units)", r$ex$lost, r$rd$lost, "exp"),
    list("Expected profit", r$ex$profit, r$rd$profit, "money"),
    list("Expected cost (co x leftover + cu x lost)", r$ex$G, r$rd$G, "money"),
    list("Starting inventory u (units)", r$u, r$u, "qty"),
    list("Units to order (Q - u, at least 0)", max(r$Qx - r$u, 0), max(r$Q - r$u, 0), "qty")
  )
  data.frame(Measure = vapply(rows, `[[`, "", 1),
             `Exact Q*` = vapply(rows, `[[`, 0, 2),
             `Rounded policy` = vapply(rows, `[[`, 0, 3),
             kind = vapply(rows, `[[`, "", 4),
             check.names = FALSE, stringsAsFactors = FALSE)
}

inv_nv_results_display <- function(res) {
  fmt <- function(x, kind, rounded) {
    switch(kind,
           qty = if (rounded) inv_int(x) else inv_dec(x),
           prob = paste0(inv_dec(x * 100, 1), "%"),
           exp = inv_dec(x),
           money = inv_money(x))
  }
  data.frame(Measure = res$Measure,
             `Exact Q*` = mapply(fmt, res$`Exact Q*`, res$kind, FALSE),
             `Rounded policy` = mapply(fmt, res$`Rounded policy`, res$kind, TRUE),
             check.names = FALSE, stringsAsFactors = FALSE)
}

inv_plot_newsvendor <- function(r) {
  mod <- r$mod
  if (r$dist$type == "normal") {
    lo <- min(max(0, r$mean - 3.5 * r$dist$sd), r$Qx)
    hi <- max(r$mean + 3.5 * r$dist$sd, r$Qx)
  } else {
    pad <- max(1, diff(range(r$dist$d)) * 0.05)
    lo <- min(r$dist$d) - pad
    hi <- max(r$dist$d) + pad
  }
  qg <- seq(max(0, lo), hi, length.out = 400)
  op <- par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
  on.exit(par(op))

  plot(qg, mod$cdf(qg), type = "l", lwd = 2, col = "#1f77b4", ylim = c(0, 1),
       xlab = "Order quantity Q", ylab = "P(demand <= Q)", main = "Critical ratio and Q*")
  grid()
  segments(min(qg), r$cr, r$Qx, r$cr, lty = 2, col = "#d62728")
  segments(r$Qx, 0, r$Qx, r$cr, lty = 2, col = "#d62728")
  points(r$Qx, r$cr, pch = 16, col = "#d62728", cex = 1.3)
  text(min(qg), r$cr, labels = paste0("critical ratio = ", inv_dec(r$cr, 3)),
       adj = c(0, -0.6), col = "#d62728", cex = 0.85)
  text(r$Qx, 0, labels = paste0("Q* = ", inv_dec(r$Qx, 1)), adj = c(-0.1, -0.6),
       col = "#d62728", cex = 0.85)

  pg <- r$profit(qg)
  plot(qg, pg, type = "l", lwd = 2, col = "#1f77b4",
       xlab = "Order quantity Q", ylab = "Expected profit ($)", main = "Expected profit")
  grid()
  abline(v = r$Q, lty = 2, col = "#d62728")
  points(r$Q, r$rd$profit, pch = 16, col = "#d62728", cex = 1.3)
  text(r$Q, min(pg), labels = paste0("Q = ", inv_int(r$Q)), adj = c(-0.1, -0.5),
       col = "#d62728", cex = 0.85)
}

inv_newsvendor_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    filedata <- inv_file_server("file")

    checks <- reactive({
      errors <- character(0)
      warnings <- character(0)
      num <- function(x) if (is.null(x) || length(x) == 0) NA_real_ else as.numeric(x)
      cc <- num(input$c); p <- num(input$p); s <- num(input$s)
      pen <- num(input$pen); u <- num(input$u)
      errors <- c(errors,
                  inv_check_col(cc, "Unit cost c"),
                  inv_check_col(p, "Selling price p"),
                  inv_check_col(s, "Salvage value s", positive = FALSE),
                  inv_check_col(pen, "Penalty cost for a lost customer", positive = FALSE),
                  inv_check_col(u, "Starting inventory u", positive = FALSE))
      if (!anyNA(c(cc, p, s, pen))) {
        if (p - cc + pen <= 0) {
          errors <- c(errors, "The underage cost cu = p - c + penalty is not positive (the selling price plus penalty must be higher than the unit cost): ordering is never profitable.")
        }
        if (cc - s <= 0) {
          errors <- c(errors, "The overage cost co = c - s is not positive: the salvage value must be lower than the unit cost.")
        }
      }

      dist <- NULL
      if (identical(input$dist, "discrete")) {
        tab <- NULL
        if (identical(input$table_source, "file")) {
          fd <- filedata()
          if (is.null(fd)) {
            errors <- c(errors, "Upload a demand table (CSV or Excel) or type the table.")
          } else if (!is.null(fd$error)) {
            errors <- c(errors, fd$error)
          } else {
            map <- inv_map_cols(fd$data, c("ndemand", "prob"))
            miss <- c("ndemand", "prob")[is.na(unlist(map[c("ndemand", "prob")]))]
            if (length(miss) > 0) {
              errors <- c(errors, inv_missing_cols_msg(miss))
            } else {
              tab <- data.frame(d = inv_to_num(fd$data[[map$ndemand]]),
                                p = inv_to_num(fd$data[[map$prob]]))
            }
          }
        } else {
          parsed <- inv_nv_parse_text(input$table_text)
          if (!is.null(parsed$error)) errors <- c(errors, parsed$error) else tab <- parsed$data
        }
        if (!is.null(tab)) {
          e <- c(inv_check_col(tab$d, "Demand values", positive = FALSE),
                 inv_check_col(tab$p, "Probabilities", positive = FALSE))
          if (length(e) == 0) {
            if (nrow(tab) < 2) e <- c(e, "The demand table needs at least two demand values.")
            if (anyDuplicated(tab$d) > 0) e <- c(e, "The demand table has repeated demand values.")
            if (isTRUE(input$normalize)) {
              if (sum(tab$p) <= 0) e <- c(e, "The frequencies add up to zero.")
              else tab$p <- tab$p / sum(tab$p)
            } else if (abs(sum(tab$p) - 1) > 1e-3) {
              e <- c(e, sprintf("The probabilities add up to %s but they must add up to 1 (tick the box below the table if they are frequencies).",
                                format(round(sum(tab$p), 4))))
            }
          }
          errors <- c(errors, e)
          if (length(e) == 0) {
            tab <- tab[order(tab$d), , drop = FALSE]
            dist <- list(type = "discrete", d = tab$d, p = tab$p / sum(tab$p))
          }
        }
      } else {
        mu <- num(input$mu); sd <- num(input$sd)
        e <- c(inv_check_col(mu, "Mean demand"), inv_check_col(sd, "Standard deviation of demand"))
        errors <- c(errors, e)
        if (length(e) == 0) {
          if (mu < 3 * sd) {
            warnings <- c(warnings, "The mean is smaller than 3 standard deviations: a normal distribution would give a noticeable probability of negative demand.")
          }
          dist <- list(type = "normal", mu = mu, sd = sd)
        }
      }
      list(errors = errors, warnings = warnings,
           params = if (length(errors) == 0) list(c = cc, p = p, s = s, pen = pen, u = u, dist = dist) else NULL)
    })

    result <- reactive({
      chk <- checks()
      inv_stop_if_errors(chk)
      pr <- chk$params
      inv_nv_calc(pr$c, pr$p, pr$s, pr$pen, pr$u, pr$dist)
    })

    output$alerts <- renderUI({
      chk <- checks()
      inv_alerts_ui(chk$errors, chk$warnings)
    })
    output$summary <- renderUI(inv_summary_box(inv_nv_sentence(result())))
    output$plot <- renderPlot(inv_plot_newsvendor(result()))
    output$params <- renderTable(inv_nv_params_table(result()), align = "lr")
    output$results <- renderTable(inv_nv_results_display(inv_nv_results(result())), align = "lrr")

    inv_download_server(output, "dl", "newsvendor_results", function() {
      r <- result()
      out <- inv_nv_results(r)
      out$kind <- NULL
      pt <- data.frame(Measure = c("Overage cost co", "Underage cost cu", "Critical ratio"),
                       `Exact Q*` = c(r$co, r$cu, r$cr), `Rounded policy` = c(r$co, r$cu, r$cr),
                       check.names = FALSE, stringsAsFactors = FALSE)
      rbind(pt, out)
    })
  })
}
