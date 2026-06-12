# runApp() auto-sources global.R; this guard covers running app.R directly
if (!exists("flood_raw")) source("global.R")
source("ui.R")
source("server.R")

shinyApp(ui, server)
