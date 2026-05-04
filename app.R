library(shiny)
library(bslib)

source("R/mod_sample_size.R")
source("R/mod_randomization.R")
source("R/mod_design_viz.R")
source("R/utils.R")

ui <- page_navbar(
  title = "Clinical Trial Design",
  theme = bs_theme(bootswatch = "flatly"),
  nav_panel(
    "Sample Size & Power",
    icon = icon("calculator"),
    mod_sample_size_ui("sample_size")
  ),
  nav_panel(
    "Randomization",
    icon = icon("shuffle"),
    mod_randomization_ui("randomization")
  ),
  nav_panel(
    "Design Visualization",
    icon = icon("chart-line"),
    mod_design_viz_ui("design_viz")
  ),
  nav_spacer(),
  nav_item(
    tags$a(
      icon("github"),
      "Source",
      href = "https://github.com/jimmy-cims/clinical-trial-design-shiny",
      target = "_blank"
    )
  )
)

server <- function(input, output, session) {
  mod_sample_size_server("sample_size")
  mod_randomization_server("randomization")
  mod_design_viz_server("design_viz")
}

shinyApp(ui, server)
