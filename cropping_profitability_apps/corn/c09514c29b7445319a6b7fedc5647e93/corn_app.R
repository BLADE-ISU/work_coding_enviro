# ==============================================================================
# corn_app.R
# Purpose: Launch Corn Profitability Calculator App
# Author: Boersma, Nicholas
# Date: 2025 Mar 18
# ==============================================================================

# Load UI, and server logic

source("ui.R")
source("server.R")

# Run the Shiny app
shinyApp(ui = ui, server = server)