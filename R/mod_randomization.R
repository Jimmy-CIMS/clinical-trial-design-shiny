mod_randomization_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 320,
      numericInput(ns("n_subjects"), "Number of Subjects", value = 60, min = 2, step = 2),
      selectInput(ns("n_arms"), "Number of Arms",
        choices = c(2, 3, 4), selected = 2
      ),
      uiOutput(ns("ratio_inputs")),
      selectInput(ns("block_size"), "Block Size",
        choices = c(2, 4, 6, 8), selected = 4
      ),
      numericInput(ns("seed"), "Random Seed", value = 42, min = 1),
      actionButton(ns("generate"), "Generate Schedule",
        class = "btn-primary w-100"
      ),
      hr(),
      downloadButton(ns("download"), "Download CSV", class = "w-100")
    ),
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header("Randomization Schedule"),
        DT::dataTableOutput(ns("schedule_table"))
      ),
      card(
        card_header("Allocation Summary"),
        plotOutput(ns("alloc_plot"), height = "300px"),
        tableOutput(ns("alloc_summary"))
      )
    )
  )
}

mod_randomization_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$ratio_inputs <- renderUI({
      n <- as.integer(input$n_arms)
      lapply(seq_len(n), function(i) {
        numericInput(ns(paste0("ratio_", i)),
          label = sprintf("Arm %s (%s) Weight", i, LETTERS[i]),
          value = 1, min = 1, max = 10, step = 1
        )
      })
    })

    schedule <- eventReactive(input$generate, {
      n <- as.integer(input$n_arms)
      ratio <- sapply(seq_len(n), function(i) {
        val <- input[[paste0("ratio_", i)]]
        if (is.null(val)) 1L else as.integer(val)
      })
      block_randomize(
        n        = input$n_subjects,
        block_size = as.integer(input$block_size),
        ratio    = ratio,
        seed     = input$seed
      )
    })

    output$schedule_table <- DT::renderDataTable({
      req(schedule())
      df <- data.frame(
        Subject = seq_along(schedule()),
        Arm     = schedule()
      )
      DT::datatable(df, options = list(pageLength = 20, dom = "tip"),
        rownames = FALSE, class = "compact"
      )
    })

    output$alloc_plot <- renderPlot({
      req(schedule())
      tbl <- table(schedule())
      barplot(tbl, col = c("#3498db", "#e74c3c", "#2ecc71", "#f39c12")[seq_along(tbl)],
        main = "Allocation by Arm", ylab = "Count", border = NA
      )
    })

    output$alloc_summary <- renderTable({
      req(schedule())
      tbl <- table(schedule())
      data.frame(
        Arm   = names(tbl),
        Count = as.integer(tbl),
        Pct   = sprintf("%.1f%%", as.numeric(tbl) / sum(tbl) * 100)
      )
    }, rownames = FALSE)

    output$download <- downloadHandler(
      filename = function() sprintf("randomization_seed%d.csv", input$seed),
      content  = function(file) {
        req(schedule())
        df <- data.frame(Subject = seq_along(schedule()), Arm = schedule())
        write.csv(df, file, row.names = FALSE)
      }
    )
  })
}
