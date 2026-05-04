mod_sample_size_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 320,
      selectInput(ns("endpoint_type"), "Endpoint Type",
        choices = c("Binary (Proportions)" = "prop", "Continuous (Means)" = "mean")
      ),
      radioButtons(ns("mode"), "Calculate",
        choices = c("Sample Size" = "n", "Power" = "power"),
        inline = TRUE
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'prop'", ns("endpoint_type")),
        numericInput(ns("p1"), "Control Rate (p1)", value = 0.30, min = 0.01, max = 0.99, step = 0.01),
        numericInput(ns("p2"), "Treatment Rate (p2)", value = 0.20, min = 0.01, max = 0.99, step = 0.01)
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'mean'", ns("endpoint_type")),
        numericInput(ns("delta"), "Effect Size (delta)", value = 5, step = 0.5),
        numericInput(ns("sd"), "Standard Deviation", value = 10, min = 0.1, step = 0.5)
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'n'", ns("mode")),
        sliderInput(ns("target_power"), "Target Power", min = 0.50, max = 0.99, value = 0.80, step = 0.01)
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'power'", ns("mode")),
        numericInput(ns("n_per_arm"), "N per Arm", value = 100, min = 5, step = 5)
      ),
      sliderInput(ns("alpha"), "Type I Error (alpha)", min = 0.01, max = 0.10, value = 0.05, step = 0.005),
      checkboxInput(ns("two_sided"), "Two-sided test", value = TRUE),
      numericInput(ns("dropout"), "Dropout Rate (%)", value = 10, min = 0, max = 50, step = 1)
    ),
    layout_columns(
      col_widths = c(4, 4, 4),
      value_box(
        title = "Result",
        value = textOutput(ns("primary_result")),
        theme = "primary"
      ),
      value_box(
        title = "Total Enrolled (with dropout)",
        value = textOutput(ns("total_enrolled")),
        theme = "secondary"
      ),
      value_box(
        title = "Effect Size",
        value = textOutput(ns("effect_size")),
        theme = "info"
      )
    ),
    card(
      card_header("Power Curve"),
      plotOutput(ns("power_curve"), height = "350px")
    )
  )
}

mod_sample_size_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    result <- reactive({
      req(input$endpoint_type, input$mode, input$alpha)
      if (input$endpoint_type == "prop") {
        req(input$p1, input$p2)
        validate(
          need(input$p1 != input$p2, "p1 and p2 must differ"),
          need(input$p1 > 0 && input$p1 < 1, "p1 must be between 0 and 1"),
          need(input$p2 > 0 && input$p2 < 1, "p2 must be between 0 and 1")
        )
        if (input$mode == "n") {
          n <- n_two_prop(input$p1, input$p2, input$alpha, input$target_power, input$two_sided)
          list(label = "N per Arm", value = n, power = input$target_power)
        } else {
          req(input$n_per_arm)
          pwr <- power_two_prop(input$p1, input$p2, input$n_per_arm, input$alpha, input$two_sided)
          list(label = "Power", value = pwr, n = input$n_per_arm)
        }
      } else {
        req(input$delta, input$sd)
        validate(
          need(input$delta != 0, "delta must be non-zero"),
          need(input$sd > 0, "SD must be positive")
        )
        if (input$mode == "n") {
          n <- n_two_mean(input$delta, input$sd, input$alpha, input$target_power, input$two_sided)
          list(label = "N per Arm", value = n, power = input$target_power)
        } else {
          req(input$n_per_arm)
          pwr <- power_two_mean(input$delta, input$sd, input$n_per_arm, input$alpha, input$two_sided)
          list(label = "Power", value = pwr, n = input$n_per_arm)
        }
      }
    })

    output$primary_result <- renderText({
      r <- result()
      if (r$label == "N per Arm") as.character(r$value)
      else scales::percent(r$value, accuracy = 0.1)
    })

    output$total_enrolled <- renderText({
      r <- result()
      n <- if (r$label == "N per Arm") r$value else r$n
      total <- ceiling(n * 2 / (1 - input$dropout / 100))
      as.character(total)
    })

    output$effect_size <- renderText({
      if (input$endpoint_type == "prop") {
        req(input$p1, input$p2)
        sprintf("%.3f", abs(input$p1 - input$p2))
      } else {
        req(input$delta, input$sd)
        sprintf("%.3f", abs(input$delta) / input$sd)
      }
    })

    output$power_curve <- renderPlot({
      req(input$endpoint_type, input$alpha)
      r <- result()
      n_range <- if (r$label == "N per Arm") {
        seq(max(5, r$value * 0.2), r$value * 2.5, length.out = 60)
      } else {
        seq(max(5, r$n * 0.2), r$n * 2.5, length.out = 60)
      }

      powers <- if (input$endpoint_type == "prop") {
        req(input$p1, input$p2)
        sapply(n_range, function(n) power_two_prop(input$p1, input$p2, n, input$alpha, input$two_sided))
      } else {
        req(input$delta, input$sd)
        sapply(n_range, function(n) power_two_mean(input$delta, input$sd, n, input$alpha, input$two_sided))
      }

      plot(n_range, powers, type = "l", lwd = 2, col = "#2c3e50",
        xlab = "N per Arm", ylab = "Power",
        ylim = c(0, 1), main = "Power vs. Sample Size"
      )
      abline(h = 0.80, lty = 2, col = "gray50")
      abline(h = 0.90, lty = 2, col = "gray70")
      grid()
    })
  })
}
