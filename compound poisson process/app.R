#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Old Faithful Geyser Data"),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
            sliderInput("bins",
                        "Number of bins:",
                        min = 1,
                        max = 50,
                        value = 30)
        ),

        # Show a plot of the generated distribution
        mainPanel(
           plotOutput("distPlot")
        )
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {

    output$distPlot <- renderPlot({
        # generate bins based on input$bins from ui.R
        x    <- faithful[, 2]
        bins <- seq(min(x), max(x), length.out = input$bins + 1)

        # draw the histogram with the specified number of bins
        hist(x, breaks = bins, col = 'darkgray', border = 'white',
             xlab = 'Waiting time to next eruption (in mins)',
             main = 'Histogram of waiting times')
    })
}

# Run the application 
shinyApp(ui = ui, server = server)
library(shiny)

# Function to simulate S(t)
simulate_S <- function(t, lambda, mu, nsim = 2000) {
  Svals <- numeric(nsim)
  
  for (i in 1:nsim) {
    N <- rpois(1, lambda * t)     # Poisson number of jumps
    X <- rexp(N, rate = mu)       # Jump sizes
    Svals[i] <- sum(X)            # Compound Poisson sum
  }
  return(Svals)
}

# Function to generate S(t) path from 1..T
simulate_path <- function(T, lambda, mu) {
  path <- numeric(T)
  S <- 0
  
  for (t in 1:T) {
    N <- rpois(1, lambda)         # Jumps in each 1-step
    if (N > 0) {
      S <- S + sum(rexp(N, mu))   # Add jumps
    }
    path[t] <- S
  }
  return(path)
}

ui <- fluidPage(
  titlePanel("Compound Poisson Process S(t) Sensitivity Explorer"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("lambda", "Poisson rate λ:", value = 1, min = 0.1),
      numericInput("mu", "Exponential rate µ:", value = 1, min = 0.1),
      numericInput("t", "Time t:", value = 100, min = 1),
      numericInput("nsim", "Simulations (for histogram):", value = 2000, min = 500),
      actionButton("go", "Run Simulation")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Histogram of S(t)", plotOutput("histPlot")),
        tabPanel("Sample Path S(t)", plotOutput("pathPlot")),
        tabPanel("Parameter Effects", verbatimTextOutput("interpret"))
      )
    )
  )
)

server <- function(input, output) {
  
  observeEvent(input$go, {
    
    # Histogram of S(t)
    Svals <- simulate_S(input$t, input$lambda, input$mu, input$nsim)
    
    output$histPlot <- renderPlot({
      hist(Svals, breaks = 50, col = "skyblue", border = "black",
           main = paste("Histogram of S(t) at t =", input$t),
           xlab = "S(t)")
    })
    
    # S(t) path
    path <- simulate_path(input$t, input$lambda, input$mu)
    
    output$pathPlot <- renderPlot({
      plot(path, type = "l", col = "blue", lwd = 2,
           xlab = "Time", ylab = "S(t)",
           main = "Sample Path of S(t)")
    })
    
    # Interpretation text
    output$interpret <- renderText({
      paste(
        "Sensitivity Analysis:\n",
        "\nImpact of λ (arrival rate):",
        "\n- Higher λ → more jumps per unit time.",
        "\n- S(t) increases faster and spreads wider.",
        "\n- Mean S(t) = λt/µ increases with λ.",
        "\n",
        "\nImpact of µ (jump size rate):",
        "\n- Higher µ → smaller jump sizes.",
        "\n- S(t) grows slower.",
        "\n- S(t) distribution shifts left.",
        "\n",
        "\nImpact of time t:",
        "\n- Longer time → more jumps accumulated.",
        "\n- S(t) becomes smoother and approaches normal for large t.",
        sep = ""
      )
    })
  })
}

shinyApp(ui = ui, server = server)

