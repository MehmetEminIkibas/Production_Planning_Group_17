# Inventory Planning - ABC analysis
# The user uploads an item list (item code, annual demand, unit cost). The app
# computes the annual $ volume, sorts the items, shows the cumulative % and
# assigns the classes A, B and C. The class limits can be changed.

# Built-in example (used when "Use built-in example" is selected)
inv_abc_example <- function() {
  data.frame(
    Item = sprintf("SKU-%03d", 1:20),
    Demand = c(12000, 8500, 600, 4300, 250, 9800, 1500, 320, 7200, 90,
               2100, 450, 3800, 160, 5200, 780, 1250, 60, 2900, 410),
    UnitCost = c(42.5, 30, 310, 12.8, 175, 4.2, 22, 95, 3.1, 480,
                 8.5, 14, 6.4, 55, 2.3, 9.9, 1.8, 120, 5.5, 3.6),
    stringsAsFactors = FALSE
  )
}

inv_abc_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      radioButtons(ns("source"), "Data:",
                   choices = c("Upload item list" = "file", "Use built-in example" = "example"),
                   selected = "example", inline = TRUE),
      conditionalPanel(
        condition = "input.source == 'file'", ns = ns,
        inv_file_ui(ns("file")),
        helpText("Columns: Item (item code), Demand (annual demand), UnitCost.",
                 "One row per item.")
      ),
      h4("Class limits"),
      numericInput(ns("limA"), "Class A: items up to this cumulative % of the $ volume:",
                   value = 80, min = 0, max = 100, step = 1),
      numericInput(ns("limB"), "Class B: items up to this cumulative %:",
                   value = 95, min = 0, max = 100, step = 1),
      helpText("Class C holds all remaining items."),
      checkboxInput(ns("cross"),
                    "Put the item that crosses a limit into the higher class",
                    value = FALSE)
    ),
    mainPanel(
      width = 8,
      uiOutput(ns("alerts")),
      uiOutput(ns("summary")),
      plotOutput(ns("plot"), height = "420px"),
      h4("Summary by class"),
      tableOutput(ns("class_table")),
      h4("ABC table (sorted by annual $ volume)"),
      inv_download_ui(ns, "dl", "Download ABC table"),
      br(), br(),
      tableOutput(ns("table"))
    )
  )
}

# Sorting, cumulative % and classes. df needs Item, Demand, UnitCost.
inv_abc_calc <- function(df, limA, limB, include_crossing = FALSE) {
  d <- data.frame(Item = df$Item, Demand = df$Demand, UnitCost = df$UnitCost,
                  stringsAsFactors = FALSE)
  d$Value <- d$Demand * d$UnitCost
  d <- d[order(-d$Value, seq_len(nrow(d))), , drop = FALSE]
  n <- nrow(d)
  total <- sum(d$Value)
  d$Pct <- d$Value / total * 100
  d$CumPct <- cumsum(d$Pct)
  d$CumItemsPct <- seq_len(n) / n * 100
  before <- d$CumPct - d$Pct
  tol <- 1e-9
  d$Class <- if (include_crossing) {
    ifelse(before < limA - tol, "A", ifelse(before < limB - tol, "B", "C"))
  } else {
    ifelse(d$CumPct <= limA + tol, "A", ifelse(d$CumPct <= limB + tol, "B", "C"))
  }
  d$Rank <- seq_len(n)
  rownames(d) <- NULL
  d
}

inv_abc_class_table <- function(d) {
  total <- sum(d$Value)
  do.call(rbind, lapply(c("A", "B", "C"), function(cl) {
    x <- d[d$Class == cl, , drop = FALSE]
    data.frame(Class = cl, Items = nrow(x),
               `% of items` = nrow(x) / nrow(d) * 100,
               `Annual $ volume` = sum(x$Value),
               `% of $ volume` = sum(x$Value) / total * 100,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
}

inv_abc_export <- function(d) {
  data.frame(
    Rank = d$Rank, Item = d$Item,
    `Annual demand` = d$Demand, `Unit cost` = d$UnitCost,
    `Annual $ volume` = d$Value, `% of total $ volume` = d$Pct,
    `Cumulative % of $ volume` = d$CumPct,
    `Cumulative % of items` = d$CumItemsPct,
    Class = d$Class, check.names = FALSE, stringsAsFactors = FALSE
  )
}

inv_abc_sentence <- function(ct, limA, limB) {
  part <- function(i) {
    sprintf("class %s: %d item%s (%.1f%% of the items) make up %.1f%% of the annual $ volume",
            ct$Class[i], ct$Items[i], if (ct$Items[i] == 1) "" else "s",
            ct$`% of items`[i], ct$`% of $ volume`[i])
  }
  sprintf("With class limits of %s%% and %s%%, %s; %s; %s. Manage class A items most tightly.",
          format(limA), format(limB), part(1), part(2), part(3))
}

inv_plot_pareto <- function(d, limA, limB) {
  n <- nrow(d)
  ymax <- max(d$Value)
  cols <- unname(c(A = "#D55E00", B = "#0072B2", C = "#999999")[d$Class])
  op <- par(mar = c(if (n <= 30) 7 else 4.5, 7, 3, 4.8))
  on.exit(par(op))
  bp <- barplot(d$Value, col = cols, border = NA,
                names.arg = if (n <= 30) d$Item else NULL, las = 2, cex.names = 0.8,
                ylim = c(0, ymax * 1.08), yaxt = "n",
                xlab = if (n > 30) "Items sorted by annual $ volume" else "",
                main = "Pareto chart of the annual $ volume")
  yt <- pretty(c(0, ymax))
  axis(2, at = yt, labels = format(yt, big.mark = ",", scientific = FALSE, trim = TRUE), las = 1)
  mtext("Annual $ volume", side = 2, line = 5.5)
  lines(bp, d$CumPct / 100 * ymax, type = "o", pch = 16, lwd = 2, cex = 0.7)
  axis(4, at = seq(0, 1, 0.2) * ymax, labels = paste0(seq(0, 100, 20), "%"), las = 1)
  mtext("Cumulative % of the $ volume", side = 4, line = 3)
  abline(h = c(limA, limB) / 100 * ymax, lty = 2, col = "grey40")
  legend("right", bty = "n", pch = c(15, 15, 15, 16), lty = c(NA, NA, NA, 1),
         col = c("#D55E00", "#0072B2", "#999999", "black"),
         legend = c("Class A", "Class B", "Class C", "Cumulative %"))
}

inv_abc_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    filedata <- inv_file_server("file")

    checks <- reactive({
      errors <- character(0)
      warnings <- character(0)

      limA <- input$limA
      limB <- input$limB
      if (is.null(limA) || is.null(limB) || is.na(limA) || is.na(limB)) {
        errors <- c(errors, "Both class limits must be entered.")
      } else if (limA <= 0 || limB > 100 || limA >= limB) {
        errors <- c(errors, "Class limits must satisfy 0 < A limit < B limit <= 100 (for example 80 and 95).")
      }

      if (identical(input$source, "example")) {
        raw <- inv_abc_example()
      } else {
        fd <- filedata()
        if (is.null(fd)) {
          return(list(errors = c(errors, "Upload an item list (CSV or Excel file) or select the built-in example."),
                      warnings = warnings, data = NULL))
        }
        if (!is.null(fd$error)) return(list(errors = c(errors, fd$error), warnings = warnings, data = NULL))
        raw <- fd$data
      }

      map <- inv_map_cols(raw, c("demand", "cost", "item"))
      missing_f <- c("demand", "cost")[is.na(unlist(map[c("demand", "cost")]))]
      if (length(missing_f) > 0) {
        return(list(errors = c(errors, inv_missing_cols_msg(missing_f)), warnings = warnings, data = NULL))
      }
      item <- if (is.na(map$item)) paste("Item", seq_len(nrow(raw))) else trimws(as.character(raw[[map$item]]))
      empty <- is.na(item) | item == ""
      item[empty] <- paste("Item", which(empty))
      df <- data.frame(Item = item, Demand = inv_to_num(raw[[map$demand]]),
                       UnitCost = inv_to_num(raw[[map$cost]]), stringsAsFactors = FALSE)
      if (anyDuplicated(df$Item) > 0) {
        warnings <- c(warnings, "Duplicate item codes found in the file.")
      }
      errors <- c(errors,
                  inv_check_col(df$Demand, "Annual demand", positive = FALSE),
                  inv_check_col(df$UnitCost, "Unit cost", positive = FALSE))
      if (length(errors) == 0 && sum(df$Demand * df$UnitCost) <= 0) {
        errors <- c(errors, "The total annual $ volume is zero: check demand and unit cost.")
      }
      list(errors = errors, warnings = warnings, data = if (length(errors) == 0) df else NULL)
    })

    abc <- reactive({
      chk <- checks()
      inv_stop_if_errors(chk)
      inv_abc_calc(chk$data, input$limA, input$limB, isTRUE(input$cross))
    })

    output$alerts <- renderUI({
      chk <- checks()
      inv_alerts_ui(chk$errors, chk$warnings)
    })

    output$summary <- renderUI({
      d <- abc()
      inv_summary_box(inv_abc_sentence(inv_abc_class_table(d), input$limA, input$limB),
                      title = "Result")
    })

    output$plot <- renderPlot(inv_plot_pareto(abc(), input$limA, input$limB))

    output$class_table <- renderTable(inv_format_table(inv_abc_class_table(abc()), digits = 1),
                                      align = "lrrrr")

    output$table <- renderTable({
      tab <- inv_format_table(inv_abc_export(abc()), digits = 2)
      tab
    }, align = "rlrrrrrrc")

    inv_download_server(output, "dl", "abc_analysis", function() inv_abc_export(abc()))
  })
}
