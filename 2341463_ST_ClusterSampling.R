library(shiny)
library(ggplot2)

# ---------------- UI ----------------
ui <- fluidPage(
  
  titlePanel("Cluster Sampling Design for Population Mean"),
  
  sidebarLayout(
    
    sidebarPanel(
      numericInput("C", "Total Clusters in Population", value = 30, min = 5),
      numericInput("m", "Average Units per Cluster (m)", value = 20),
      numericInput("S", "Population Std. Deviation (S)", value = 15),
      numericInput("rho", "Intracluster Correlation (ρ)", value = 0.02),
      numericInput("conf", "Confidence Level", value = 0.95),
      numericInput("d", "Margin of Error (d)", value = 2),
      numericInput("cost", "Cost per Cluster", value = 200),
      numericInput("time", "Time per Cluster", value = 5),
      actionButton("calc", "Compute")
    ),
    
    mainPanel(
      h4("Cluster Sampling Results"),
      tableOutput("resultTable"),
      hr(),
      h4("Experimental Design Plot"),
      plotOutput("clusterPlot")
    )
  )
)

# ---------------- SERVER ----------------
server <- function(input, output) {
  
  observeEvent(input$calc, {
    
    Z <- qnorm(1 - (1 - input$conf)/2)
    d <- input$d
    S <- input$S
    m <- input$m
    rho <- input$rho
    
    # -------- DESIGN EFFECT (SAMPLING BIAS) --------
    deff <- 1 + (m - 1) * rho
    
    # -------- REQUIRED TOTAL SAMPLE SIZE --------
    n_srs <- (Z^2 * S^2) / (d^2)
    n_cluster <- ceiling(n_srs * deff)
    
    # -------- REQUIRED NUMBER OF CLUSTERS --------
    k <- ceiling(n_cluster / m)
    
    total_cost <- k * input$cost
    total_time <- k * input$time
    
    result_df <- data.frame(
      Parameter = c(
        "Design Effect (Sampling Bias)",
        "Total Sample Size Required",
        "Number of Clusters Selected",
        "Total Survey Cost",
        "Total Survey Time"
      ),
      Value = c(
        round(deff, 3),
        n_cluster,
        k,
        total_cost,
        total_time
      )
    )
    
    output$resultTable <- renderTable({
      result_df
    }, rownames = FALSE)
    
    # -------- EXPERIMENTAL DESIGN PLOT --------
    output$clusterPlot <- renderPlot({
      plot_df <- data.frame(
        Cluster = paste("C", 1:k),
        Units = rep(m, k)
      )
      
      ggplot(plot_df, aes(x = Cluster, y = Units, fill = Cluster)) +
        geom_bar(stat = "identity", width = 0.6) +
        labs(
          title = "Experimental Design: Cluster-wise Sample Allocation",
          x = "Selected Clusters",
          y = "Units Sampled per Cluster"
        ) +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1),
              legend.position = "none")
    })
    
  })
}

# ---------------- RUN APP ----------------
shinyApp(ui = ui, server = server)
