mod_design_viz_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 320,
      selectInput(ns("design_type"), "Trial Design",
        choices = c(
          "Parallel Group"        = "parallel",
          "Crossover (2x2)"       = "crossover",
          "Factorial (2x2)"       = "factorial",
          "Group Sequential"      = "gsd"
        )
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'gsd'", ns("design_type")),
        numericInput(ns("n_interim"), "Number of Interim Analyses", value = 2, min = 1, max = 5),
        selectInput(ns("spending_fn"), "Alpha Spending Function",
          choices = c("O'Brien-Fleming" = "obf", "Pocock" = "pocock", "Lan-DeMets" = "ld")
        )
      ),
      numericInput(ns("n_arms_viz"), "Number of Arms", value = 2, min = 2, max = 4),
      numericInput(ns("n_per_arm_viz"), "N per Arm", value = 100, min = 10, step = 10),
      numericInput(ns("study_duration"), "Study Duration (months)", value = 24, min = 1),
      numericInput(ns("accrual_period"), "Accrual Period (months)", value = 18, min = 1)
    ),
    layout_columns(
      col_widths = c(12),
      card(
        card_header("Trial Schema"),
        plotOutput(ns("schema_plot"), height = "400px")
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Accrual & Follow-up Timeline"),
        plotOutput(ns("timeline_plot"), height = "280px")
      ),
      card(
        card_header("Design Summary"),
        tableOutput(ns("design_summary"))
      )
    )
  )
}

mod_design_viz_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    output$schema_plot <- renderPlot({
      n_arms <- input$n_arms_viz
      design  <- input$design_type

      par(mar = c(2, 2, 3, 2))
      plot.new()
      plot.window(xlim = c(0, 10), ylim = c(0, n_arms + 1))
      title(main = switch(design,
        parallel  = "Parallel Group Design",
        crossover = "2x2 Crossover Design",
        factorial = "2x2 Factorial Design",
        gsd       = "Group Sequential Design"
      ), cex.main = 1.4)

      arm_colors <- c("#3498db", "#e74c3c", "#2ecc71", "#f39c12")[seq_len(n_arms)]

      if (design == "parallel") {
        # Randomization box
        rect(1, (n_arms + 1) / 2 - 0.3, 2.5, (n_arms + 1) / 2 + 0.3,
          col = "#ecf0f1", border = "#2c3e50", lwd = 2)
        text(1.75, (n_arms + 1) / 2, "R", cex = 1.5, font = 2)

        # Arms
        for (i in seq_len(n_arms)) {
          y <- i
          segments(2.5, (n_arms + 1) / 2, 3.5, y, lwd = 2, col = "#7f8c8d")
          rect(3.5, y - 0.25, 6.5, y + 0.25, col = arm_colors[i], border = NA)
          text(5, y, sprintf("Arm %s  (n = %d)", LETTERS[i], input$n_per_arm_viz),
            col = "white", font = 2, cex = 1.1)
          segments(6.5, y, 7.5, y, lwd = 2, col = "#7f8c8d")
          rect(7.5, y - 0.25, 9, y + 0.25, col = "#ecf0f1", border = "#2c3e50")
          text(8.25, y, "Outcome", cex = 0.9)
        }

      } else if (design == "crossover") {
        periods <- c("Period 1", "Period 2")
        seqs    <- list(c("A", "B"), c("B", "A"))
        for (i in 1:2) {
          y <- i * 1.5
          text(0.5, y, sprintf("Seq %d", i), font = 2, cex = 1.1)
          for (j in 1:2) {
            col_idx <- match(seqs[[i]][j], c("A", "B"))
            rect(1.5 + (j - 1) * 3.5, y - 0.3, 4.5 + (j - 1) * 3.5, y + 0.3,
              col = arm_colors[col_idx], border = NA)
            text(3 + (j - 1) * 3.5, y,
              sprintf("%s: Trt %s", periods[j], seqs[[i]][j]),
              col = "white", font = 2)
          }
          if (i == 1) {
            segments(4.5, y, 5, y, lty = 2, col = "gray50")
            text(5.5, y + 0.5, "Washout", cex = 0.8, col = "gray40")
          }
        }

      } else if (design == "factorial") {
        factors <- list(
          c("A-/B-", "A+/B-"),
          c("A-/B+", "A+/B+")
        )
        cols <- c("#ecf0f1", "#3498db", "#e74c3c", "#9b59b6")
        k <- 1
        for (row in 1:2) {
          for (col in 1:2) {
            rect(col * 2.5, row * 1.5 - 0.3, col * 2.5 + 2, row * 1.5 + 0.3,
              col = cols[k], border = "#2c3e50", lwd = 1.5)
            text(col * 2.5 + 1, row * 1.5,
              factors[[row]][col], cex = 1.1, font = 2)
            k <- k + 1
          }
        }
        text(5.5, 3.5, "Factor B+", cex = 1, col = "#2c3e50")
        text(5.5, 1.5, "Factor B-", cex = 1, col = "#2c3e50")
        text(3,   0.7, "Factor A-", cex = 1, col = "#2c3e50")
        text(5.5, 0.7, "Factor A+", cex = 1, col = "#2c3e50")

      } else if (design == "gsd") {
        n_interim <- min(input$n_interim, 5)
        n_looks   <- n_interim + 1
        x_looks   <- seq(1.5, 8.5, length.out = n_looks)
        # Boundaries
        obf_z <- c(4.56, 2.79, 2.34, 2.09, 1.96)[seq_len(n_looks)]
        y_scale <- 2.5
        for (i in seq_along(x_looks)) {
          # Upper boundary
          rect(x_looks[i] - 0.3, y_scale, x_looks[i] + 0.3, y_scale + obf_z[i] * 0.3,
            col = "#e74c3c", border = NA)
          # Lower boundary
          rect(x_looks[i] - 0.3, y_scale - obf_z[i] * 0.3, x_looks[i] + 0.3, y_scale,
            col = "#3498db", border = NA)
          lab <- if (i < n_looks) sprintf("IA%d", i) else "Final"
          text(x_looks[i], 0.3, lab, cex = 0.9)
          text(x_looks[i], y_scale + obf_z[i] * 0.3 + 0.2,
            sprintf("%.2f", obf_z[i]), cex = 0.75, col = "#c0392b")
        }
        abline(h = y_scale, lty = 2, col = "gray60")
        text(0.5, y_scale, "H0", cex = 1, col = "gray40")
      }
    })

    output$timeline_plot <- renderPlot({
      total   <- input$study_duration
      accrual <- min(input$accrual_period, total)
      followup <- total - accrual

      par(mar = c(4, 5, 2, 1))
      plot.new()
      plot.window(xlim = c(0, total), ylim = c(0, 3))
      title(xlab = "Months", cex.lab = 1.1)

      rect(0, 1.6, accrual, 2.4, col = "#3498db", border = NA)
      rect(accrual, 0.6, total, 1.4, col = "#2ecc71", border = NA)

      text(accrual / 2, 2, sprintf("Accrual\n%d mo", accrual),
        col = "white", font = 2, cex = 0.9)
      if (followup > 0) {
        text(accrual + followup / 2, 1, sprintf("Follow-up\n%d mo", followup),
          col = "white", font = 2, cex = 0.9)
      }

      axis(1, at = pretty(c(0, total)))
      abline(v = accrual, lty = 2, col = "gray50")
    })

    output$design_summary <- renderTable({
      data.frame(
        Parameter = c("Design", "Arms", "N per Arm", "Total N",
          "Study Duration", "Accrual Period", "Follow-up"),
        Value = c(
          switch(input$design_type,
            parallel  = "Parallel Group",
            crossover = "2x2 Crossover",
            factorial = "2x2 Factorial",
            gsd       = "Group Sequential"
          ),
          as.character(input$n_arms_viz),
          as.character(input$n_per_arm_viz),
          as.character(input$n_arms_viz * input$n_per_arm_viz),
          sprintf("%d months", input$study_duration),
          sprintf("%d months", input$accrual_period),
          sprintf("%d months", max(0, input$study_duration - input$accrual_period))
        )
      )
    }, rownames = FALSE, striped = TRUE)
  })
}
