function(input, output, session) {

  e <- new.env()
  data("spruce", package = "CathyProject2", envir = e)
  spruce <- e$spruce


  BHDiameter <- Height <- r2 <- x <- NULL

  optima <- reactiveValues(
    global = NULL,
    local = NULL,
    optim_result = NULL
  )

  observe({

    optima$global <- optimize(
      function(xk) myknot(xk, spruce$BHDiameter, spruce$Height),
      range(spruce$BHDiameter),
      maximum = TRUE
    )$maximum


    if(diff(input$search_range) > 0.5) {
      opt <- optimize(
        function(xk) myknot(xk, spruce$BHDiameter, spruce$Height),
        input$search_range,
        maximum = TRUE
      )
      optima$local <- opt$maximum
      optima$optim_result <- list(
        root = opt$maximum,
        objective = opt$objective
      )
    } else {
      optima$local <- NULL
      optima$optim_result <- NULL
    }
  })


  observeEvent(input$plot_click, {
    updateSliderInput(session, "xk", value = round(input$plot_click$x, 2))
  })


  output$regression_plot <- renderPlot({
    x_k <- input$xk
    model <- lm(Height ~ BHDiameter + I((BHDiameter - x_k) * (BHDiameter > x_k)),
                data = spruce)


    gg <- ggplot2::ggplot(spruce, ggplot2::aes(BHDiameter, Height)) +
      ggplot2::geom_point(color = "darkgreen") +
      ggplot2::geom_smooth(
        method = "lm",
        formula = y ~ x + I((x - x_k) * (x > x_k)),
        se = FALSE,
        color = "blue",
        linewidth = 1
      ) +
      ggplot2::labs(title = "Piecewise Regression") +
      ggplot2::theme_minimal()


    if(!is.null(optima$global)) {
      global_y <- predict(model, newdata = data.frame(BHDiameter = optima$global))
      gg <- gg +
        ggplot2::annotate("point",
                          x = optima$global,
                          y = global_y,
                          color = "green",
                          size = 4)
    }


    if(!is.null(optima$local)) {
      local_y <- predict(model, newdata = data.frame(BHDiameter = optima$local))
      gg <- gg +
        ggplot2::annotate("point",
                          x = optima$local,
                          y = local_y,
                          color = "purple",
                          size = 4)
    }

    gg
  })


  output$r2_plot <- renderPlot({
    x_seq <- seq(5.8, 29.8, length.out = 200)
    r2_vals <- sapply(x_seq, function(xk) myknot(xk, spruce$BHDiameter, spruce$Height))

    ggplot2::ggplot(data.frame(x = x_seq, r2 = r2_vals), ggplot2::aes(x, r2)) +
      ggplot2::geom_line(color = "black", linewidth = 1) +
      ggplot2::geom_vline(xintercept = input$xk, linetype = "dashed", color = "gray") +
      ggplot2::scale_y_continuous(limits = c(0.65, 0.85)) +
      ggplot2::labs(title = "Determination of possible knots",
                    x = "Knot",
                    y = "R-squared") +
      ggplot2::theme_minimal()
  })


  output$optim_info <- renderPrint({
    if(!is.null(optima$optim_result)) {
      optima$optim_result
    } else {
      "Adjust the search interval to find local maxima"
    }
  })
}
