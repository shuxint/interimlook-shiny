library(shiny)
library(interimlook)

ui <- fluidPage(
  titlePanel("interimlook | Group Sequential Design Dashboard"),
  sidebarLayout(
    sidebarPanel(
      numericInput("alpha", "One-sided alpha", 0.025, min=0.001, max=0.2),
      textInput("info", "Information fractions", "0.50, 0.75, 1.00"),
      selectInput(
        "spending",
        "Alpha-spending method",
        choices=c("O'Brien-Fleming"="obf",
                  "Pocock"="pocock",
                  "Nominal"="nominal")
      ),
      numericInput("drift", "Drift (effect size on Z scale)", 2),
      numericInput("nsim", "Monte Carlo simulations", 10000,
                   min=100, max=1000000, step=1000),
      numericInput("seed", "Random seed", 123),
      actionButton("calculate", "Calculate / Update", class="btn-primary")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Design Explorer",
          h3("Comparison of interim monitoring designs"),
          div(style="overflow-x:auto;", tableOutput("comparison")),
          h3("Cumulative alpha spending"),
          plotOutput("alphaPlot", height="350px"),
          h3("Efficacy boundaries"),
          plotOutput("boundaryPlot", height="350px")
        ),
        tabPanel(
          "Operating Characteristics",
          h3("Analytical operating characteristics"),
          verbatimTextOutput("ocSummary"),
          div(style="overflow-x:auto;", tableOutput("ocTable")),
          plotOutput("ocPlot", height="350px")
        ),
        tabPanel(
          "Monte Carlo Validation",
          h3("Simulation results"),
          verbatimTextOutput("simSummary"),
          div(style="overflow-x:auto;", tableOutput("simTable")),
          h4("Comparison: analytical vs simulated rejection probability"),
          plotOutput("validationPlot", height="350px")
        ),
        tabPanel(
          "Methodology",
          h3("Group sequential monitoring"),
          p("Repeated unadjusted interim hypothesis tests can inflate the overall Type I error rate."),
          p("Alpha-spending approaches allocate the total significance level across planned analyses."),
          h4("O'Brien-Fleming"),
          p("Conservative early stopping boundaries, with more evidence required at early looks."),
          h4("Pocock"),
          p("More evenly distributed monitoring boundaries across looks."),
          h4("Nominal"),
          p("Unadjusted nominal testing at each look; included as a comparison rather than an error-controlled design."),
          h4("Operating characteristics"),
          p("Analytical calculations estimate rejection probability and expected information under a specified drift."),
          h4("Monte Carlo validation"),
          p("Simulation estimates rejection probability and its Monte Carlo uncertainty, allowing comparison with analytical calculations.")
        )
      )
    )
  )
)

server <- function(input, output, session) {

  params <- eventReactive(input$calculate, {
    info <- as.numeric(trimws(strsplit(input$info, ",")[[1]]))
    validate(
      need(length(info) >= 1 && all(is.finite(info)),
           "Enter valid comma-separated information fractions."),
      need(all(info > 0 & info <= 1),
           "Information fractions must be between 0 and 1."),
      need(all(diff(info) > 0),
           "Information fractions must be strictly increasing."),
      need(abs(tail(info, 1) - 1) < 1e-8,
           "The final information fraction must be 1."),
      need(is.finite(input$alpha) && input$alpha > 0 && input$alpha < 1,
           "Alpha must be between 0 and 1."),
      need(is.finite(input$drift), "Drift must be finite."),
      need(input$nsim >= 100, "Use at least 100 simulations.")
    )
    list(info=info, alpha=input$alpha,
         spending=input$spending, drift=input$drift,
         nsim=as.integer(input$nsim), seed=as.integer(input$seed))
  }, ignoreNULL=FALSE)

  comparison <- reactive({
    p <- params()
    compare_interim(p$info, alpha=p$alpha)
  })

  design <- reactive({
    p <- params()
    interim_design(p$info, alpha=p$alpha, spending=p$spending)
  })

  oc <- reactive({
    p <- params()
    operating_characteristics(design(), drift=p$drift)
  })

  sim <- eventReactive(input$calculate, {
    p <- params()
    simulate_interim(
      interim_design(p$info, alpha=p$alpha, spending=p$spending),
      drift=p$drift, n_sim=p$nsim, seed=p$seed
    )
  }, ignoreNULL=FALSE)

  output$comparison <- renderTable({
    comparison()
  }, digits=6, striped=TRUE, hover=TRUE)

  output$alphaPlot <- renderPlot({
    x <- comparison()
    methods <- unique(x$spending)
    cols <- c(obf="#2563eb", pocock="#16a34a", nominal="#dc2626")
    plot(NA, xlim=c(0,1), ylim=c(0,max(x$cumulative_alpha)*1.08),
         xlab="Information fraction", ylab="Cumulative alpha",
         main="Cumulative alpha by spending method")
    grid()
    for (m in methods) {
      d <- x[x$spending == m,]
      lines(d$information, d$cumulative_alpha,
            type="b", pch=19, lwd=2, col=cols[m])
    }
    legend("topleft", legend=methods, col=cols[methods],
           lwd=2, pch=19, bty="n")
  })

  output$boundaryPlot <- renderPlot({
    x <- comparison()
    methods <- unique(x$spending)
    cols <- c(obf="#2563eb", pocock="#16a34a", nominal="#dc2626")
    plot(NA, xlim=c(0,1), ylim=range(x$boundary_z, finite=TRUE),
         xlab="Information fraction", ylab="Efficacy boundary (Z)",
         main="Stopping boundaries")
    grid()
    for (m in methods) {
      d <- x[x$spending == m,]
      lines(d$information, d$boundary_z,
            type="b", pch=19, lwd=2, col=cols[m])
    }
    legend("topright", legend=methods, col=cols[methods],
           lwd=2, pch=19, bty="n")
  })

  output$ocSummary <- renderPrint({
    x <- oc()
    cat("Rejection probability:", round(x$rejection_probability, 6), "\n")
    cat("Expected information:", round(x$expected_information, 6), "\n")
  })

  output$ocTable <- renderTable({
    oc()$looks
  }, digits=6, striped=TRUE)

  output$ocPlot <- renderPlot({
    x <- oc()$looks
    plot(x$information, x$cumulative_rejection,
         type="b", pch=19, lwd=2,
         xlab="Information fraction",
         ylab="Cumulative rejection probability",
         main="Analytical cumulative rejection probability")
    grid()
  })

  output$simSummary <- renderPrint({
    x <- sim()
    cat("Simulations:", x$n_sim, "\n")
    cat("Simulated rejection probability:",
        round(x$rejection_probability, 6), "\n")
    cat("Monte Carlo SE:", round(x$mc_se, 6), "\n")
    cat("Monte Carlo CI:",
        paste(round(x$mc_ci, 6), collapse=" to "), "\n")
    cat("Expected information:", round(x$expected_information, 6), "\n")
    cat("Analytical rejection probability:",
        round(oc()$rejection_probability, 6), "\n")
  })

  output$simTable <- renderTable({
    sim()$looks
  }, digits=6, striped=TRUE)

  output$validationPlot <- renderPlot({
    a <- oc()$rejection_probability
    s <- sim()$rejection_probability
    ci <- sim()$mc_ci
    ylim <- range(c(0, 1, a, s, ci))
    plot(c(1,2), c(a,s), type="n",
         xlim=c(0.5,2.5), ylim=ylim,
         xaxt="n", xlab="", ylab="Rejection probability",
         main="Analytical vs Monte Carlo")
    axis(1, at=c(1,2), labels=c("Analytical","Simulation"))
    points(c(1,2), c(a,s), pch=19, cex=1.6)
    segments(2, ci[1], 2, ci[2], lwd=3)
    segments(1.93, ci[1], 2.07, ci[1])
    segments(1.93, ci[2], 2.07, ci[2])
    grid()
  })
}

shinyApp(ui, server)
