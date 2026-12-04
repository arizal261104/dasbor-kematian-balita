# =============================================================================
# app.R: berkas utama untuk publikasi (Posit Connect Cloud memilih berkas ini
# sebagai "Primary file"). Isinya hanya memanggil global.R, ui.R, dan server.R.
# =============================================================================
library(shiny)
source("global.R", local = FALSE)
ui <- source("ui.R", local = TRUE, encoding = "UTF-8")$value
server <- source("server.R", local = TRUE, encoding = "UTF-8")$value
shinyApp(ui = ui, server = server)
