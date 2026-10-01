library(shiny)
library(visNetwork)

# Pulls in build_package_tree()/plot_package_tree(), build_ecosystem_tree()/
# plot_ecosystem_tree(), and their shared helpers (hex_data_uri(),
# get_pkg_authors(), etc). The demo calls at the bottom of vistree.R are
# guarded behind interactive(), so sourcing it here doesn't re-run them.
source("vistree.R")

ui <- fluidPage(
  tags$style("
    #back { margin: 12px; }
  "),
  uiOutput("back_ui"),
  visNetworkOutput("view", height = "800px")
)

server <- function(input, output, session) {
  # NULL = showing the ecosystem view; a package name string = drilled
  # into that package's function tree. This one value is the entire
  # navigation state for the app.
  current_pkg <- reactiveVal(NULL)

  # The ecosystem view sweeps description/author lookups across ~30
  # packages -- too expensive to rebuild every time someone clicks
  # "back". Built once per session (not inside a reactive) and reused.
  ecosystem_widget <- plot_ecosystem_tree()

  output$view <- renderVisNetwork({
    if (is.null(current_pkg())) {
      ecosystem_widget
    } else {
      plot_package_tree(current_pkg())
    }
  })

  observeEvent(input$node_clicked, {
    # Only the ecosystem view sends node_clicked (plot_package_tree()
    # doesn't wire it up), so this only fires when there's actually
    # somewhere to drill into. Guards against the hub's own sentinel id
    # and against the "deselect" (null) case from clicking empty canvas.
    if (is.null(current_pkg())) {
      clicked <- input$node_clicked
      if (!is.null(clicked) && !identical(clicked, "tidyverse::self")) {
        current_pkg(clicked)
      }
    }
  })

  observeEvent(input$back, {
    current_pkg(NULL)
  })

  output$back_ui <- renderUI({
    if (!is.null(current_pkg())) {
      actionButton("back", "← Back to {tidyverse}")
    }
  })
}

shinyApp(ui, server)
