# Inventory Planning - shared helpers
# Used by inventory_abc.R, inventory_eoq.R, inventory_epq.R,
# inventory_discount.R and inventory_newsvendor.R.
# Everything here is plain ASCII on purpose (safe on every OS / locale).

library(shiny)
library(readxl)


# ---------------------------------------------------------------------------
# Time units
# ---------------------------------------------------------------------------

inv_units <- c("Day" = "day", "Week" = "week", "Month" = "month", "Year" = "year")

# Number of periods of a time unit in one year
inv_periods_per_year <- function(unit, working_days) {
  switch(unit, day = working_days, week = 52, month = 12, year = 1, NA_real_)
}

# Time unit selectors + working days per year (sidebar block)
inv_time_ui <- function(ns, lead_time = TRUE, demand_unit = "week", lt_unit = "week") {
  tagList(
    h4("Time units"),
    selectInput(ns("demand_unit"), "Time unit of demand:",
                choices = inv_units, selected = demand_unit),
    if (lead_time) {
      selectInput(ns("lt_unit"), "Time unit of lead time:",
                  choices = inv_units, selected = lt_unit)
    },
    numericInput(ns("work_days"), "Working days per year:",
                 value = 250, min = 1, max = 366, step = 1),
    uiOutput(ns("unit_note"))
  )
}

# Server side of the time block. Call inside moduleServer:
#   time <- inv_time_server(input, output)
# time() returns list(wd, demand_unit, lt_unit, ppy_d, ppy_l, errors)
#   rate per year = value * ppy_d      time in years = value / ppy_l
inv_time_server <- function(input, output, lead_time = TRUE) {
  output$unit_note <- renderUI({
    wd <- input$work_days
    req(wd, !is.na(wd))
    helpText(sprintf(
      "1 year = 12 months = 52 weeks = %s working days. Demand, production and lead time are converted to a yearly basis before any calculation.",
      format(wd)))
  })
  reactive({
    errors <- character(0)
    wd <- input$work_days
    if (is.null(wd) || is.na(wd) || wd <= 0 || wd > 366) {
      errors <- c(errors, "Working days per year must be a number between 1 and 366.")
      wd <- 250
    }
    du <- if (is.null(input$demand_unit)) "week" else input$demand_unit
    lu <- if (!lead_time) du else if (is.null(input$lt_unit)) "week" else input$lt_unit
    list(wd = wd, demand_unit = du, lt_unit = lu,
         ppy_d = inv_periods_per_year(du, wd),
         ppy_l = inv_periods_per_year(lu, wd),
         errors = errors)
  })
}

inv_unit_factors <- function(wd) c(year = 1, month = 12, week = 52, day = wd)

# Picks the largest unit in which the time span is at least one
inv_pick_unit <- function(years, wd) {
  f <- inv_unit_factors(wd)
  if (!is.finite(years) || years <= 0) return(list(unit = "day", factor = f[["day"]]))
  for (u in names(f)) {
    if (years * f[[u]] >= 0.995) return(list(unit = u, factor = f[[u]]))
  }
  list(unit = "day", factor = f[["day"]])
}

# "4.0 weeks" style label for a time span given in years
inv_time_label <- function(years, wd, unit = NULL) {
  if (!is.finite(years)) return("n/a")
  pu <- if (is.null(unit)) inv_pick_unit(years, wd) else
    list(unit = unit, factor = inv_unit_factors(wd)[[unit]])
  v <- years * pu$factor
  txt <- if (abs(v) >= 100) format(round(v), big.mark = ",", trim = TRUE) else
    format(round(v, 1), nsmall = 1, trim = TRUE)
  paste(txt, if (abs(v - 1) < 0.05) pu$unit else paste0(pu$unit, "s"))
}


# ---------------------------------------------------------------------------
# Number formatting
# ---------------------------------------------------------------------------

inv_int <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
inv_dec <- function(x, d = 2) {
  format(round(x, d), big.mark = ",", nsmall = d, scientific = FALSE, trim = TRUE)
}
inv_money <- function(x) paste0("$", inv_dec(x, 2))

# Formats numeric columns of a data frame for display (whole numbers without
# decimals, others with `digits` decimals, thousands separators, NA = blank)
inv_format_table <- function(df, digits = 2, max_rows = 500) {
  df <- utils::head(df, max_rows)
  for (nm in names(df)) {
    x <- df[[nm]]
    if (is.numeric(x)) {
      whole <- all(abs(x - round(x)) < 1e-9, na.rm = TRUE)
      txt <- if (whole) {
        format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
      } else {
        format(round(x, digits), nsmall = digits, big.mark = ",", scientific = FALSE, trim = TRUE)
      }
      df[[nm]] <- ifelse(is.na(x), "", txt)
    }
  }
  df
}


# ---------------------------------------------------------------------------
# Alerts (input checks) and summary box
# ---------------------------------------------------------------------------

inv_alerts_ui <- function(errors = character(0), warnings = character(0)) {
  tagList(
    if (length(errors) > 0) {
      div(class = "alert alert-danger", role = "alert",
          strong("Please fix the following input problems:"),
          tags$ul(lapply(errors, tags$li)))
    },
    if (length(warnings) > 0) {
      div(class = "alert alert-warning", role = "alert",
          strong("Note:"),
          tags$ul(lapply(warnings, tags$li)))
    }
  )
}

# Stops an output silently when the inputs have errors (the alert box above
# the results already explains what is wrong)
inv_stop_if_errors <- function(chk) {
  validate(need(length(chk$errors) == 0, message = FALSE))
}

inv_summary_box <- function(text, title = "Policy") {
  div(class = "alert alert-success", style = "font-size: 16px;",
      strong(paste0(title, ": ")), text)
}

# Row list such as "rows 2, 5, 9" (at most 8 shown)
inv_rows <- function(idx) {
  shown <- paste(utils::head(idx, 8), collapse = ", ")
  if (length(idx) > 8) shown <- paste0(shown, ", ...")
  paste(if (length(idx) == 1) "row" else "rows", shown)
}

# Checks a numeric vector: missing, negative (or zero when positive = TRUE)
inv_check_col <- function(v, label, positive = TRUE, allow_missing = FALSE) {
  n <- length(v)
  where <- function(idx) if (n == 1) "" else paste0(" (", inv_rows(idx), ")")
  msgs <- character(0)
  miss <- which(is.na(v))
  if (!allow_missing && length(miss) > 0) {
    msgs <- c(msgs, sprintf("%s: missing or non-numeric value%s.", label, where(miss)))
  }
  bad <- which(!is.na(v) & (if (positive) v <= 0 else v < 0))
  if (length(bad) > 0) {
    msgs <- c(msgs, sprintf("%s: %s values are not allowed%s.", label,
                            if (positive) "zero or negative" else "negative", where(bad)))
  }
  msgs
}


# ---------------------------------------------------------------------------
# File reading (CSV or Excel) and column matching
# ---------------------------------------------------------------------------

# Converts text such as "1,250.5", "1.250,5", "$12" to numbers (NA if not numeric)
inv_to_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- trimws(as.character(x))
  x <- gsub("[$[:space:]]", "", x)
  has_dot <- grepl(".", x, fixed = TRUE)
  has_comma <- grepl(",", x, fixed = TRUE)
  if (any(has_comma) && !any(has_dot)) {
    x <- gsub(",", ".", x, fixed = TRUE)      # decimal comma
  } else {
    x <- gsub(",", "", x, fixed = TRUE)       # thousands separator
  }
  suppressWarnings(as.numeric(x))
}

# Reads a csv/txt (separator detected automatically) or Excel file
# Returns list(data = data.frame or NULL, error = message or NULL)
inv_read_table <- function(path, ext, sheet = NULL) {
  df <- tryCatch({
    if (ext %in% c("xlsx", "xls")) {
      as.data.frame(readxl::read_excel(path, sheet = if (is.null(sheet)) 1 else sheet),
                    stringsAsFactors = FALSE)
    } else if (ext %in% c("csv", "txt")) {
      first <- readLines(path, n = 1, warn = FALSE)
      chars <- strsplit(first, "", useBytes = TRUE)[[1]]
      seps <- c(",", ";", "\t")
      counts <- vapply(seps, function(s) sum(chars == s), numeric(1))
      sep <- if (max(counts) == 0) "," else seps[which.max(counts)]
      read_with <- function(enc) {
        utils::read.table(path, header = TRUE, sep = sep, quote = "\"", fill = TRUE,
                          check.names = FALSE, stringsAsFactors = FALSE,
                          colClasses = "character", strip.white = TRUE,
                          comment.char = "", na.strings = c("", "NA"),
                          fileEncoding = enc, blank.lines.skip = TRUE)
      }
      tryCatch(read_with("UTF-8-BOM"), error = function(e) read_with("latin1"))
    } else {
      stop("Unsupported file type. Please upload a .csv, .xlsx or .xls file.")
    }
  }, error = function(e) e)
  if (inherits(df, "error")) {
    return(list(data = NULL, error = paste("The file could not be read:", conditionMessage(df))))
  }
  if (nrow(df) > 0) {
    m <- as.matrix(df)
    keep <- rowSums(!is.na(m) & trimws(m) != "") > 0
    df <- df[keep, , drop = FALSE]
  }
  if (nrow(df) == 0 || ncol(df) == 0) {
    return(list(data = NULL, error = "The file has no data rows."))
  }
  rownames(df) <- NULL
  list(data = df, error = NULL)
}

# Upload widget (file + Excel sheet selector). Used as a nested module.
inv_file_ui <- function(id, label = "Upload item list (CSV or Excel):") {
  ns <- NS(id)
  tagList(
    fileInput(ns("file"), label, accept = c(".csv", ".txt", ".xlsx", ".xls")),
    uiOutput(ns("sheet_ui"))
  )
}

# Returns reactive(list(data, error, name)) or NULL while nothing is uploaded
inv_file_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ext <- reactive({
      req(input$file)
      tolower(tools::file_ext(input$file$name))
    })
    output$sheet_ui <- renderUI({
      req(input$file, ext() %in% c("xlsx", "xls"))
      sheets <- tryCatch(readxl::excel_sheets(input$file$datapath), error = function(e) NULL)
      req(length(sheets) > 1)
      selectInput(session$ns("sheet"), "Excel sheet:", choices = sheets)
    })
    reactive({
      if (is.null(input$file)) return(NULL)
      res <- inv_read_table(input$file$datapath, ext(), sheet = input$sheet)
      res$name <- input$file$name
      res
    })
  })
}

# Accepted column names (lower case, letters and digits only)
inv_syn <- list(
  item   = c("item", "itemcode", "code", "itemid", "sku", "partnumber", "part",
             "product", "itemname", "name", "id"),
  demand = c("annualdemand", "demand", "demandrate", "annualusage", "usage",
             "annualvolume", "d", "lambda"),
  cost   = c("unitcost", "cost", "unitprice", "costperunit", "c"),
  K      = c("ordercost", "orderingcost", "setupcost", "setup", "k", "fixedordercost",
             "costperorder", "orderingsetupcost"),
  h      = c("holdingcost", "holdingcostperunit", "h", "holding", "carryingcost"),
  I      = c("interestrate", "holdingrate", "holdingcostrate", "interest", "carryingrate", "i"),
  L      = c("leadtime", "lt", "tau", "deliverytime", "l"),
  P      = c("productionrate", "prodrate", "productioncapacity", "production", "rate", "p"),
  qty    = c("minqty", "minimumquantity", "minquantity", "lowerbound", "breakpoint",
             "from", "quantity", "qty", "min", "q"),
  price  = c("unitprice", "price", "unitcost", "cost", "c"),
  prob   = c("probability", "prob", "frequency", "freq", "weight", "count", "p"),
  ndemand = c("demand", "demandvalue", "quantity", "units", "d")
)

inv_norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))

# Finds the column of `df` for every field (each column is used once).
# Returns a named list of column names (NA when not found).
inv_map_cols <- function(df, fields) {
  nm <- inv_norm(names(df))
  used <- logical(length(nm))
  out <- list()
  for (f in fields) {
    syn <- inv_syn[[f]]
    hit <- NA_integer_
    for (s in syn) {
      i <- which(nm == s & !used)
      if (length(i) > 0) { hit <- i[1]; break }
    }
    if (is.na(hit)) {
      for (s in syn[nchar(syn) >= 4]) {
        i <- which(startsWith(nm, s) & !used)
        if (length(i) > 0) { hit <- i[1]; break }
      }
    }
    if (!is.na(hit)) used[hit] <- TRUE
    out[[f]] <- if (is.na(hit)) NA_character_ else names(df)[hit]
  }
  out
}

inv_field_label <- c(
  item = "Item code", demand = "Annual demand / demand", cost = "Unit cost",
  K = "Order (setup) cost K", h = "Holding cost h", I = "Interest rate I",
  L = "Lead time", P = "Production rate P", qty = "Minimum quantity",
  price = "Unit price", prob = "Probability", ndemand = "Demand"
)

inv_missing_cols_msg <- function(missing_fields) {
  vapply(missing_fields, function(f) {
    sprintf("Column not found in the file: %s (accepted names: %s).",
            inv_field_label[[f]], paste(utils::head(inv_syn[[f]][nchar(inv_syn[[f]]) > 1], 4), collapse = ", "))
  }, character(1), USE.NAMES = FALSE)
}


# ---------------------------------------------------------------------------
# Downloads (CSV always, Excel when the writexl package is installed)
# ---------------------------------------------------------------------------

inv_has_xlsx <- function() requireNamespace("writexl", quietly = TRUE)

inv_download_ui <- function(ns, id, label = "Download table") {
  tagList(
    downloadButton(ns(paste0(id, "_csv")), paste(label, "(CSV)"), class = "btn-sm"),
    if (inv_has_xlsx()) {
      downloadButton(ns(paste0(id, "_xlsx")), paste(label, "(Excel)"), class = "btn-sm")
    }
  )
}

inv_download_server <- function(output, id, filename, table_fun) {
  output[[paste0(id, "_csv")]] <- downloadHandler(
    filename = function() paste0(filename, ".csv"),
    content = function(file) utils::write.csv(table_fun(), file, row.names = FALSE, na = "")
  )
  if (inv_has_xlsx()) {
    output[[paste0(id, "_xlsx")]] <- downloadHandler(
      filename = function() paste0(filename, ".xlsx"),
      content = function(file) writexl::write_xlsx(table_fun(), file)
    )
  }
}


# ---------------------------------------------------------------------------
# Reorder point (also when the lead time is longer than the cycle time)
# lambda: units per year, Q: order quantity, tau: lead time in years
# n  = orders already on the way when a new order is placed = floor(tau / T)
# R  = stock on hand at which to order = lambda * tau - n * Q
# RP = inventory position (on hand + on order) at which to order = lambda * tau
# ---------------------------------------------------------------------------

inv_reorder <- function(lambda, Q, tau) {
  cycle <- Q / lambda
  n <- floor(tau / cycle + 1e-9)
  list(n = n, R = pmax(0, lambda * tau - n * Q), RP = lambda * tau)
}


# ---------------------------------------------------------------------------
# Shared sidebar and item table for the EOQ and EPQ pages
# ---------------------------------------------------------------------------

inv_item_sidebar_ui <- function(ns, epq = FALSE) {
  cols_help <- if (epq) {
    "Columns: Item, Demand, ProductionRate, SetupCost, plus HoldingCost (h) or InterestRate and UnitCost."
  } else {
    "Columns: Item, Demand, OrderCost, plus HoldingCost (h) or InterestRate and UnitCost. LeadTime is optional."
  }
  tagList(
    radioButtons(ns("source"), "Input source:",
                 choices = c("Manual input" = "manual", "Upload item list" = "file"),
                 inline = TRUE),
    conditionalPanel(
      condition = "input.source == 'file'", ns = ns,
      inv_file_ui(ns("file")),
      helpText(cols_help, "Demand",
               if (epq) "and production rate are" else "is",
               "given in the time unit chosen below. Every row is one item.")
    ),
    conditionalPanel(
      condition = "input.source == 'manual'", ns = ns,
      numericInput(ns("demand"), "Demand (units per time unit):", value = 50, min = 0),
      if (epq) numericInput(ns("P"), "Production rate P (units per time unit):", value = 200, min = 0),
      numericInput(ns("K"), if (epq) "Setup cost per production run K ($):" else "Order cost per order K ($):",
                   value = 100, min = 0),
      numericInput(ns("c"), "Unit cost c ($):", value = 65, min = 0),
      if (!epq) numericInput(ns("lead"), "Lead time (in the lead time unit):", value = 1.5, min = 0)
    ),
    radioButtons(ns("hold_mode"), "Holding cost:",
                 choices = c("Interest rate x unit cost  (h = I x c)" = "I",
                             "Enter h directly ($ per unit per year)" = "h")),
    conditionalPanel(
      condition = "input.source == 'manual' && input.hold_mode == 'I'", ns = ns,
      numericInput(ns("I"), "Interest rate I (fraction per year, e.g. 0.20):", value = 0.20, min = 0, step = 0.01)
    ),
    conditionalPanel(
      condition = "input.source == 'manual' && input.hold_mode == 'h'", ns = ns,
      numericInput(ns("h"), "Holding cost h ($ per unit per year):", value = 13, min = 0)
    ),
    inv_time_ui(ns, lead_time = !epq)
  )
}

# Reactive list(errors, warnings, items) with one row per item:
#   Item, lambda (units/year), P (units/year, EPQ), K, h ($/unit/year), c, tau (years)
inv_items_build <- function(input, filedata, time, epq = FALSE) {
  reactive({
    tm <- time()
    errors <- tm$errors
    warnings <- character(0)
    fail <- function(msg) list(errors = c(errors, msg), warnings = warnings, items = NULL)
    hold_mode <- if (is.null(input$hold_mode)) "I" else input$hold_mode
    num <- function(x) if (is.null(x) || length(x) == 0) NA_real_ else as.numeric(x)

    if (identical(input$source, "file")) {
      fd <- filedata()
      if (is.null(fd)) return(fail("Upload an item list (CSV or Excel file) or switch to manual input."))
      if (!is.null(fd$error)) return(fail(fd$error))
      df <- fd$data
      map <- inv_map_cols(df, c("demand", "K", "h", "I", "P", "L", "cost", "item"))
      need <- c("demand", "K", if (hold_mode == "h") "h" else c("I", "cost"), if (epq) "P")
      missing_f <- need[is.na(unlist(map[need]))]
      if (length(missing_f) > 0) return(fail(inv_missing_cols_msg(missing_f)))
      col <- function(f) {
        if (is.na(map[[f]])) rep(NA_real_, nrow(df)) else inv_to_num(df[[map[[f]]]])
      }
      items <- if (is.na(map$item)) paste("Item", seq_len(nrow(df))) else trimws(as.character(df[[map$item]]))
      items[is.na(items) | items == ""] <- paste("Item", which(is.na(items) | items == ""))
      std <- data.frame(Item = items, demand = col("demand"), K = col("K"), h = col("h"),
                        I = col("I"), c = col("cost"), L = col("L"), P = col("P"),
                        stringsAsFactors = FALSE)
      if (epq || is.na(map$L)) {
        std$L <- 0
        if (!epq) warnings <- c(warnings, "No lead time column found in the file: lead time is taken as 0.")
      }
      if (anyDuplicated(std$Item) > 0) {
        warnings <- c(warnings, "Duplicate item codes found: a number was added to make them unique.")
        std$Item <- make.unique(std$Item, sep = "_")
      }
    } else {
      std <- data.frame(Item = "Item", demand = num(input$demand), K = num(input$K),
                        h = num(input$h), I = num(input$I), c = num(input$c),
                        L = if (epq) 0 else num(input$lead),
                        P = if (epq) num(input$P) else NA_real_,
                        stringsAsFactors = FALSE)
    }

    errors <- c(errors,
                inv_check_col(std$demand, "Demand"),
                if (epq) inv_check_col(std$P, "Production rate P"),
                inv_check_col(std$K, if (epq) "Setup cost K" else "Order cost K"),
                if (!epq) inv_check_col(std$L, "Lead time", positive = FALSE))
    if (hold_mode == "h") {
      errors <- c(errors, inv_check_col(std$h, "Holding cost h"),
                  inv_check_col(std$c, "Unit cost c", positive = FALSE, allow_missing = TRUE))
    } else {
      errors <- c(errors, inv_check_col(std$I, "Interest rate I"), inv_check_col(std$c, "Unit cost c"))
      if (any(std$I > 1, na.rm = TRUE)) {
        errors <- c(errors, "Interest rate I must be a fraction of the unit cost per year (e.g. 0.20 for 20%).")
      }
    }
    if (length(errors) > 0) return(list(errors = errors, warnings = warnings, items = NULL))

    out <- data.frame(
      Item = std$Item,
      lambda = std$demand * tm$ppy_d,
      P = std$P * tm$ppy_d,
      K = std$K,
      h = if (hold_mode == "h") std$h else std$I * std$c,
      c = std$c,
      tau = std$L / tm$ppy_l,
      stringsAsFactors = FALSE
    )
    if (epq) {
      bad <- which(out$P <= out$lambda)
      if (length(bad) > 0) {
        errors <- c(errors, sprintf(
          "Production rate P must be greater than the demand rate lambda; otherwise the item can never be produced faster than it is used (P <= lambda for %s).",
          paste(utils::head(out$Item[bad], 5), collapse = ", ")))
        return(list(errors = errors, warnings = warnings, items = NULL))
      }
    }
    list(errors = errors, warnings = warnings, items = out)
  })
}

# Item selector shown only when there is more than one item
inv_item_selector <- function(session, input, calc) {
  renderUI({
    items <- calc()$Item
    if (length(items) < 2) return(NULL)
    sel <- isolate(input$item)
    selectInput(session$ns("item"), "Show details for item:", choices = items,
                selected = if (!is.null(sel) && sel %in% items) sel else items[1])
  })
}

inv_pick_row <- function(input, calc) {
  i <- if (is.null(input$item)) 1 else match(input$item, calc$Item)
  if (is.na(i)) i <- 1
  calc[i, , drop = FALSE]
}
