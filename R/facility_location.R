# Facility Location module
# Implemented with base R; no additional package is required.

loc_ui <- function(id) {
  ns <- NS(id)
  navbarMenu("Facility Location",
    tabPanel("Factor Rating & Break-even",
      sidebarLayout(
        sidebarPanel(width=4,
          h4("Weighted factor rating"),
          textInput(ns("fr_factors"), "Factor names (comma-separated)", "Cost, Access, Labour"),
          textAreaInput(ns("fr_weights"), "Factor weights", "0.4, 0.35, 0.25", rows=2),
          textInput(ns("fr_sites"), "Candidate site names (comma-separated)", "Site A, Site B, Site C"),
          helpText("Enter one row per factor and one column per site."),
          textAreaInput(ns("fr_scores"), "Factor scores matrix", "8, 7, 9\n6, 9, 7\n7, 8, 6", rows=4),
          actionButton(ns("fr_go"), "Rank candidate sites", class="btn-primary"),
          hr(),
          h4("Break-even analysis"),
          textAreaInput(ns("be_costs"), "One site per line: name, fixed cost, variable cost", "Site A, 12000, 8\nSite B, 18000, 6\nSite C, 9000, 10", rows=4),
          numericInput(ns("be_volume"), "Production volume to compare", 2000, min=0),
          numericInput(ns("be_max"), "Maximum volume on chart", 5000, min=1),
          actionButton(ns("be_go"), "Calculate break-even", class="btn-primary")
        ),
        mainPanel(h4("Weighted scores and ranking"), tableOutput(ns("fr_result")),
          h4("Total cost lines"), plotOutput(ns("be_plot"), height="350px"),
          tableOutput(ns("be_cross")), verbatimTextOutput(ns("be_summary")))
      )
    ),
    tabPanel("Load-distance & Centre of Gravity",
      sidebarLayout(
        sidebarPanel(width=4,
          helpText("Existing point format: name, x, y, load. Candidate format: name, x, y."),
          textAreaInput(ns("ld_points"), "Existing points and loads", "P1, 2, 3, 10\nP2, 8, 4, 15\nP3, 5, 10, 8", rows=4),
          textAreaInput(ns("ld_sites"), "Candidate sites", "A, 3, 4\nB, 7, 6\nC, 5, 8", rows=3),
          radioButtons(ns("ld_metric"), "Distance metric", choices=c("Rectilinear"="rect","Euclidean"="euclid"), inline=TRUE),
          actionButton(ns("ld_go"), "Calculate load-distance", class="btn-primary")
        ),
        mainPanel(tableOutput(ns("ld_result")), verbatimTextOutput(ns("ld_cog")))
      )
    ),
    tabPanel("Single New Facility",
      sidebarLayout(
        sidebarPanel(width=4,
          helpText("Enter one existing point per line: name, x, y, weight."),
          textAreaInput(ns("sf_points"), "Coordinates and weights", "P1, 2, 3, 10\nP2, 8, 4, 12\nP3, 5, 10, 11", rows=5),
          numericInput(ns("sf_tol"), "Weiszfeld convergence tolerance", 0.000001, min=0.000000001, step=0.000001),
          numericInput(ns("sf_maxit"), "Maximum iterations", 100, min=1, step=1),
          actionButton(ns("sf_go"), "Solve single-facility problem", class="btn-primary")
        ),
        mainPanel(h4("Rectilinear minisum: weighted median"),
          tableOutput(ns("sf_xsort")), tableOutput(ns("sf_ysort")),
          verbatimTextOutput(ns("sf_rect")),
          h4("Euclidean minisum: Weiszfeld iterations"),
          tableOutput(ns("sf_iterations")), verbatimTextOutput(ns("sf_euclid")))
      )
    )
  )
}

loc_read_records <- function(txt, expected, label) {
  lines <- strsplit(gsub("\\r","",txt), "\n", fixed=TRUE)[[1]]
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) stop(paste(label,"cannot be empty."))
  rows <- lapply(lines,function(line) trimws(strsplit(line,",",fixed=TRUE)[[1]]))
  if (any(lengths(rows)!=expected)) stop(paste(label,"must have",expected,"comma-separated fields per row."))
  do.call(rbind,rows)
}

loc_weighted_median <- function(x,w) {
  ord <- order(x)
  xs <- x[ord]; ws <- w[ord]; cw <- cumsum(ws)
  idx <- which(cw >= sum(ws)/2)[1]
  list(value=xs[idx], sorted=data.frame(Coordinate=xs,Weight=ws,Cumulative.weight=cw))
}

loc_server <- function(id) {
  moduleServer(id,function(input,output,session) {
    fr <- eventReactive(input$fr_go,{
      factors <- trimws(strsplit(input$fr_factors,",",fixed=TRUE)[[1]])
      sites <- trimws(strsplit(input$fr_sites,",",fixed=TRUE)[[1]])
      w <- scan(text=input$fr_weights,what=numeric(),sep=",",quiet=TRUE)
      scores <- do.call(rbind,lapply(strsplit(trimws(input$fr_scores),"\n",fixed=TRUE)[[1]],function(z) as.numeric(trimws(strsplit(trimws(z),"[,;\\t ]+")[[1]]))))
      if(length(w)!=length(factors)||nrow(scores)!=length(factors)||ncol(scores)!=length(sites)) stop("Weights, factor names and score matrix dimensions must agree.")
      if(any(!is.finite(w))||any(w<0)||sum(w)<=0||any(!is.finite(scores))) stop("Weights and scores must be finite; weights must be non-negative and have a positive sum.")
      wn <- w/sum(w)
      totals <- as.numeric(crossprod(wn,scores))
      out <- data.frame(Site=sites,Weighted.score=round(totals,4),Rank=rank(-totals,ties.method="min"))
      out[order(out$Rank),]
    })
    output$fr_result <- renderTable(fr(),rownames=FALSE)

    be <- eventReactive(input$be_go,{
      raw <- loc_read_records(input$be_costs,3,"Site cost rows")
      fixed <- suppressWarnings(as.numeric(raw[,2])); variable <- suppressWarnings(as.numeric(raw[,3]))
      if(anyNA(fixed)||anyNA(variable)||any(!is.finite(fixed))||any(!is.finite(variable))||any(fixed<0)||any(variable<0)) stop("Fixed and variable costs must be finite, non-negative numbers.")
      if(input$be_volume<0||input$be_max<=0) stop("Volume values must be non-negative and chart maximum must be positive.")
      list(names=raw[,1],fixed=fixed,variable=variable,volume=input$be_volume,max=input$be_max,
           crossover=if(length(fixed) < 2) data.frame(Site.1=character(),Site.2=character(),Crossover.volume=numeric()) else
             do.call(rbind,lapply(combn(seq_along(fixed),2,simplify=FALSE),function(p) {
               den <- variable[p[1]]-variable[p[2]]
               q <- if(abs(den)<1e-12) NA_real_ else (fixed[p[2]]-fixed[p[1]])/den
               data.frame(Site.1=raw[p[1],1],Site.2=raw[p[2],1],Crossover.volume=q)
             })))
    })
    output$be_plot <- renderPlot({
      z<-be(); q<-seq(0,z$max,length.out=200)
      costs<-sapply(seq_along(z$fixed),function(i) z$fixed[i]+z$variable[i]*q)
      matplot(q,costs,type="l",lty=1,lwd=2,xlab="Production volume",ylab="Total cost",
              main="Break-even analysis")
      legend("topleft",legend=z$names,col=seq_along(z$names),lty=1,lwd=2,bty="n")
      abline(v=z$volume,lty=2)
    })
    output$be_cross <- renderTable(be()$crossover,rownames=FALSE)
    output$be_summary <- renderPrint({
      z<-be(); total<-z$fixed+z$variable*z$volume; i<-which.min(total)
      cat("At volume",z$volume,"the cheapest site is",z$names[i],
          "with total cost",round(total[i],2),".\n")
      cat("Costs at selected volume:\n")
      for(j in seq_along(total)) cat(z$names[j],":",round(total[j],2),"\n")
    })

    ld <- eventReactive(input$ld_go,{
      pts<-loc_read_records(input$ld_points,4,"Existing point rows")
      sites<-loc_read_records(input$ld_sites,3,"Candidate site rows")
      px<-as.numeric(pts[,2]); py<-as.numeric(pts[,3]); loads<-as.numeric(pts[,4])
      sx<-as.numeric(sites[,2]); sy<-as.numeric(sites[,3])
      if(anyNA(c(px,py,loads,sx,sy))||any(!is.finite(c(px,py,loads,sx,sy)))||any(loads<0)||sum(loads)<=0) stop("Coordinates must be finite and loads non-negative with a positive total.")
      if(input$ld_metric=="rect") d<-outer(sx,px,function(a,b) abs(a-b))+outer(sy,py,function(a,b) abs(a-b))
      else d<-sqrt(outer(sx,px,function(a,b)(a-b)^2)+outer(sy,py,function(a,b)(a-b)^2))
      score<-as.numeric(d%*%loads)
      cog<-c(sum(px*loads)/sum(loads),sum(py*loads)/sum(loads))
      list(result=data.frame(Candidate=sites[,1],Load.distance=round(score,4))[order(score),],cog=cog)
    })
    output$ld_result <- renderTable(ld()$result,rownames=FALSE)
    output$ld_cog <- renderPrint({z<-ld();cat("Centre of gravity: x =",round(z$cog[1],4),", y =",round(z$cog[2],4),"\n")})

    sf <- eventReactive(input$sf_go,{
      pts<-loc_read_records(input$sf_points,4,"Point rows")
      x<-as.numeric(pts[,2]); y<-as.numeric(pts[,3]); w<-as.numeric(pts[,4])
      if(anyNA(c(x,y,w))||any(!is.finite(c(x,y,w)))||any(w<0)||sum(w)<=0) stop("Coordinates must be finite and weights non-negative with a positive total.")
      mx<-loc_weighted_median(x,w); my<-loc_weighted_median(y,w)
      gx<-sum(x*w)/sum(w); gy<-sum(y*w)/sum(w)
      cur<-c(gx,gy); hist<-list(); tol<-input$sf_tol; maxit<-as.integer(input$sf_maxit)
      if(tol<=0||maxit<1) stop("Tolerance and iteration limit must be positive.")
      converged<-FALSE
      for(k in seq_len(maxit)) {
        dd<-sqrt((x-cur[1])^2+(y-cur[2])^2)
        if(any(dd<tol)) {
          at <- which(dd < tol)
          z <- c(x[at[1]], y[at[1]])
          other <- which(dd >= tol)
          w0 <- sum(w[at])
          if(!length(other)) {
            nxt <- z
          } else {
            rx <- sum(w[other] * (x[other] - z[1]) / dd[other])
            ry <- sum(w[other] * (y[other] - z[2]) / dd[other])
            rnorm <- sqrt(rx^2 + ry^2)
            if(rnorm <= w0 + tol) {
              nxt <- z
            } else {
              tx <- sum(w[other] * x[other] / dd[other]) / sum(w[other] / dd[other])
              ty <- sum(w[other] * y[other] / dd[other]) / sum(w[other] / dd[other])
              eta <- w0 / rnorm
              nxt <- (1 - eta) * c(tx, ty) + eta * z
            }
          }
        } else {
          nxt<-c(sum(w*x/dd)/sum(w/dd),sum(w*y/dd)/sum(w/dd))
        }
        delta<-sqrt(sum((nxt-cur)^2))
        hist[[k]]<-data.frame(Iteration=k,X=cur[1],Y=cur[2],Next.X=nxt[1],Next.Y=nxt[2],Change=delta)
        cur<-nxt
        if(delta<tol){converged<-TRUE;break}
      }
      list(xsort=mx$sorted,ysort=my$sorted,rect=c(mx$value,my$value),gravity=c(gx,gy),
           euclid=cur,iterations=do.call(rbind,hist),converged=converged)
    })
    output$sf_xsort <- renderTable(sf()$xsort,rownames=FALSE)
    output$sf_ysort <- renderTable(sf()$ysort,rownames=FALSE)
    output$sf_rect <- renderPrint({z<-sf();cat("Weighted-median location: x =",z$rect[1],", y =",z$rect[2],"\n")})
    output$sf_iterations <- renderTable(sf()$iterations,rownames=FALSE,digits=6)
    output$sf_euclid <- renderPrint({
      z<-sf();cat("Gravity starting point: (",round(z$gravity[1],6),", ",round(z$gravity[2],6),")\n",sep="")
      cat("Weiszfeld solution: (",round(z$euclid[1],6),", ",round(z$euclid[2],6),")\n",sep="")
      cat(if(z$converged) "Converged." else "Maximum iteration limit reached.")
    })
  })
}
