# Facility Layout module
# All calculations use base R so the app does not require additional packages.

fl_parse_matrix <- function(x, name, numeric = TRUE) {
  lines <- strsplit(trimws(x), "\n", fixed = TRUE)[[1]]
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) stop(paste(name, "cannot be empty."))
  rows <- lapply(lines, function(z) {
    vals <- trimws(strsplit(trimws(z), "[,;\\t ]+")[[1]])
    if (numeric) {
      suppressWarnings(v <- as.numeric(vals))
      if (anyNA(v) || any(!is.finite(v))) stop(paste(name, "must contain only finite numbers."))
      v
    } else vals
  })
  lens <- lengths(rows)
  if (length(unique(lens)) != 1) stop(paste(name, "must be rectangular (same number of columns in each row)."))
  do.call(rbind, rows)
}

fl_parse_vector <- function(x, name) {
  vals <- trimws(unlist(strsplit(trimws(x), "[,;\\n\\t ]+")))
  vals <- vals[nzchar(vals)]
  if (!length(vals)) stop(paste(name, "cannot be empty."))
  suppressWarnings(v <- as.numeric(vals))
  if (anyNA(v) || any(!is.finite(v))) stop(paste(name, "must contain only finite numbers."))
  v
}

fl_rect_distance <- function(x, y) abs(outer(x, x, "-")) + abs(outer(y, y, "-"))

# Hungarian algorithm for a square cost matrix (Kuhn-Munkres potentials).
fl_hungarian <- function(cost) {
  n <- nrow(cost)
  if (n != ncol(cost)) stop("The assignment cost matrix must be square.")
  u <- numeric(n + 1); v <- numeric(n + 1)
  p <- integer(n + 1); way <- integer(n + 1)
  for (i in seq_len(n)) {
    p[1] <- i
    j0 <- 1
    minv <- rep(Inf, n + 1)
    used <- rep(FALSE, n + 1)
    repeat {
      used[j0] <- TRUE
      i0 <- p[j0]
      delta <- Inf; j1 <- 0
      for (j in 2:(n + 1)) if (!used[j]) {
        cur <- cost[i0, j - 1] - u[i0 + 1] - v[j]
        if (cur < minv[j]) { minv[j] <- cur; way[j] <- j0 }
        if (minv[j] < delta) { delta <- minv[j]; j1 <- j }
      }
      if (!is.finite(delta)) stop("No feasible assignment exists.")
      for (j in seq_len(n + 1)) {
        if (used[j]) { u[p[j] + 1] <- u[p[j] + 1] + delta; v[j] <- v[j] - delta }
        else minv[j] <- minv[j] - delta
      }
      j0 <- j1
      if (p[j0] == 0) break
    }
    repeat {
      j1 <- way[j0]
      p[j0] <- p[j1]
      j0 <- j1
      if (j0 == 1) break
    }
  }
  assignment <- integer(n)
  for (j in 2:(n + 1)) if (p[j] > 0) assignment[p[j]] <- j - 1
  assignment
}

fl_ui <- function(id) {
  ns <- NS(id)
  navbarMenu("Facility Layout",
    tabPanel("From-to Chart",
      sidebarLayout(
        sidebarPanel(width = 4,
          textInput(ns("ft_names"), "Department names (comma-separated)", "A, B, C"),
          textAreaInput(ns("ft_trips"), "Trips matrix (rows separated by lines)", "0, 10, 5\n8, 0, 12\n4, 6, 0", rows = 4),
          textAreaInput(ns("ft_dist"), "Distance matrix", "0, 4, 7\n4, 0, 3\n7, 3, 0", rows = 4),
          numericInput(ns("ft_rate"), "Cost per unit distance", 2, min = 0, step = 0.1),
          actionButton(ns("ft_go"), "Calculate", class = "btn-primary")
        ),
        mainPanel(h4("Cost matrix"), uiOutput(ns("ft_cost")),
          h4("Row and column totals"), tableOutput(ns("ft_totals")),
          verbatimTextOutput(ns("ft_summary")))
      )
    ),
    tabPanel("Assignment Model",
      sidebarLayout(
        sidebarPanel(width = 4,
          textInput(ns("as_machines"), "Machine names (comma-separated)", "M1, M2, M3"),
          textInput(ns("as_locations"), "Location names (comma-separated)", "L1, L2, L3, L4"),
          helpText("Enter one row per machine and one column per location. Use M for a forbidden pair."),
          textAreaInput(ns("as_cost"), "Assignment cost matrix", "8, 6, M, 7\n5, 9, 4, 8\n7, M, 6, 5", rows = 4),
          actionButton(ns("as_go"), "Find optimal assignment", class = "btn-primary")
        ),
        mainPanel(tableOutput(ns("as_result")), verbatimTextOutput(ns("as_summary")))
      )
    ),
    tabPanel("Pairwise Exchange (CRAFT)",
      sidebarLayout(
        sidebarPanel(width = 4,
          textInput(ns("cr_names"), "Department names (comma-separated)", "A, B, C, D"),
          textAreaInput(ns("cr_x"), "Centroid x coordinates", "0, 5, 10, 5", rows = 2),
          textAreaInput(ns("cr_y"), "Centroid y coordinates", "0, 0, 0, 6", rows = 2),
          textAreaInput(ns("cr_flow"), "Flow matrix", "0, 5, 2, 1\n5, 0, 4, 2\n2, 4, 0, 6\n1, 2, 6, 0", rows = 5),
          actionButton(ns("cr_go"), "Run pairwise exchange", class = "btn-primary")
        ),
        mainPanel(h4("Final layout"), tableOutput(ns("cr_layout")),
          h4("Candidate exchanges by iteration"), tableOutput(ns("cr_candidates")),
          verbatimTextOutput(ns("cr_summary")))
      )
    )
  )
}

fl_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ft <- eventReactive(input$ft_go, {
      names <- trimws(strsplit(input$ft_names, ",", fixed = TRUE)[[1]])
      trips <- fl_parse_matrix(input$ft_trips, "Trips matrix")
      dist <- fl_parse_matrix(input$ft_dist, "Distance matrix")
      n <- length(names)
      if (nrow(trips) != n || ncol(trips) != n || !all(dim(dist) == c(n,n))) stop("Names, trips and distance matrices must have matching n × n dimensions.")
      if (any(trips < 0) || any(dist < 0) || input$ft_rate < 0) stop("Trips, distances and unit cost must be non-negative.")
      cost <- trips * dist * input$ft_rate
      dimnames(cost) <- list(names, names)
      list(cost = cost, row = rowSums(cost), col = colSums(cost), total = sum(cost),
           max = which(cost == max(cost), arr.ind = TRUE))
    })
    output$ft_cost <- renderUI({
      z <- ft(); m <- z$cost
      cells <- lapply(seq_len(nrow(m)), function(i) {
        do.call(tags$tr, c(list(tags$th(rownames(m)[i])),
          lapply(seq_len(ncol(m)), function(j) tags$td(
            sprintf("%.2f", m[i,j]),
            style = if (m[i,j] == max(m)) "background:#ffe08a;font-weight:bold;" else ""))))
      })
      header <- do.call(tags$tr, c(list(tags$th("From / To")), lapply(colnames(m), tags$th)))
      tags$table(class="table table-bordered table-condensed",
        tags$thead(header), tags$tbody(cells))
    })
    output$ft_totals <- renderTable({
      z <- ft()
      data.frame(Department = names(z$row), Row.total = round(z$row, 2),
                 Column.total = round(z$col, 2), check.names = FALSE)
    }, rownames = FALSE)
    output$ft_summary <- renderPrint({
      z <- ft()
      cat("Total cost:", round(z$total, 2), "\nLargest cell(s):\n")
      invisible(apply(z$max, 1, function(r) cat(rownames(z$cost)[r[1]], "→", colnames(z$cost)[r[2]],
                                      "=", round(z$cost[r[1],r[2]],2), "\n")))
    })

    assignment <- eventReactive(input$as_go, {
      machines <- trimws(strsplit(input$as_machines, ",", fixed=TRUE)[[1]])
      locations <- trimws(strsplit(input$as_locations, ",", fixed=TRUE)[[1]])
      raw <- strsplit(gsub("\\r", "", input$as_cost), "\n", fixed=TRUE)[[1]]
      raw <- raw[nzchar(trimws(raw))]
      mat <- do.call(rbind, lapply(raw, function(line) trimws(strsplit(trimws(line), "[,;\\t ]+")[[1]])))
      storage.mode(mat) <- "character"
      if (nrow(mat) != length(machines) || ncol(mat) != length(locations)) stop("Cost matrix dimensions must match the machine and location counts.")
      if (length(locations) < length(machines)) stop("This interface expects at least as many locations as machines.")
      forbidden <- mat == "M" | mat == "m"
      nums <- matrix(0, nrow(mat), ncol(mat))
      suppressWarnings(nums[!forbidden] <- as.numeric(mat[!forbidden]))
      if (any(!is.finite(nums[!forbidden])) || any(nums[!forbidden] < 0)) stop("Allowed assignment costs must be finite, non-negative numbers.")
      nloc <- length(locations)
      padded <- matrix(0, nloc, nloc)
      padded[seq_along(machines),] <- nums
      big <- max(c(nums, 1)) * (nloc + 1) * 1e6
      padded[seq_along(machines),][forbidden] <- big
      padded[seq_along(machines),] <- ifelse(forbidden, big, nums)
      if (nloc > length(machines)) padded[(length(machines)+1):nloc,] <- 0
      a <- fl_hungarian(padded)
      if (any(forbidden[cbind(seq_along(machines), a[seq_along(machines)])])) stop("No feasible assignment exists under the forbidden-pair restrictions.")
      rows <- data.frame(Machine = c(machines, rep("Dummy machine", nloc-length(machines))),
                         Location = locations[a],
                         Cost = c(nums[cbind(seq_along(machines), a[seq_along(machines)])],
                                  rep(0, nloc-length(machines))))
      list(rows=rows, total=sum(rows$Cost), dummy=max(0,nloc-length(machines)))
    })
    output$as_result <- renderTable({ assignment()$rows }, rownames=FALSE)
    output$as_summary <- renderPrint({
      z <- assignment()
      cat("Optimal total cost:", round(z$total, 2), "\n")
      if (z$dummy) cat("Dummy machines added:", z$dummy, "(unused locations)\n")
    })

    craft <- eventReactive(input$cr_go, {
      names <- trimws(strsplit(input$cr_names, ",", fixed=TRUE)[[1]])
      x <- fl_parse_vector(input$cr_x, "x coordinates")
      y <- fl_parse_vector(input$cr_y, "y coordinates")
      flow <- fl_parse_matrix(input$cr_flow, "Flow matrix")
      n <- length(names)
      if (length(x)!=n || length(y)!=n || !all(dim(flow)==c(n,n))) stop("Names, coordinates and flow matrix dimensions must match.")
      if (any(flow < 0)) stop("Flows must be non-negative.")
      costfun <- function(xx, yy) {
        d <- abs(outer(xx,xx,"-")) + abs(outer(yy,yy,"-"))
        sum(flow*d)
      }
      xx <- x; yy <- y; current <- costfun(xx,yy)
      allcand <- list(); iter <- 0
      repeat {
        pairs <- if (n >= 2) combn(n,2) else matrix(integer(),2,0)
        if (!ncol(pairs)) break
        vals <- apply(pairs,2,function(p) {
          tx<-xx; ty<-yy; tx[p]<-rev(tx[p]); ty[p]<-rev(ty[p]); costfun(tx,ty)
        })
        iter <- iter+1
        allcand[[iter]] <- data.frame(Iteration=iter, Exchange=paste(names[pairs[1,]], names[pairs[2,]], sep=" ↔ "),
                                      Candidate.cost=round(vals,4), stringsAsFactors=FALSE)
        best <- which.min(vals)
        if (vals[best] >= current - 1e-9) break
        p <- pairs[,best]; xx[p]<-rev(xx[p]); yy[p]<-rev(yy[p]); current<-vals[best]
      }
      list(layout=data.frame(Department=names,x=xx,y=yy),
           candidates=if(length(allcand)) do.call(rbind,allcand) else data.frame(),
           initial=costfun(x,y), final=current, iterations=length(allcand))
    })
    output$cr_layout <- renderTable({ craft()$layout }, rownames=FALSE)
    output$cr_candidates <- renderTable({ craft()$candidates }, rownames=FALSE)
    output$cr_summary <- renderPrint({
      z<-craft()
      cat("Initial cost:", round(z$initial,2), "\nFinal cost:", round(z$final,2),
          "\nIterations evaluated:", z$iterations, "\n")
    })
  })
}
