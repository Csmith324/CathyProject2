library(shiny)
library(ggplot2)

fluidPage(
  titlePanel("Spruce Data: Piecewise Regression"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("xk", "Choose knot:",
                  min = 5.8,
                  max = 29.8,
                  value = 17.44,
                  step = 0.01),
      sliderInput("search_range", "Choose L and U for root interval:",
                  min = 5.8,
                  max = 29.8,
                  value = c(11, 14),
                  step = 0.01),
      helpText("Click on the top plot to set knot position")
    ),
    mainPanel(
      plotOutput("regression_plot", click = "plot_click"),
      plotOutput("r2_plot"),
      verbatimTextOutput("optim_info")
    )
  )
)
