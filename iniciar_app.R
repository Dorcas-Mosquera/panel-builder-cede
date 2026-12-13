# Lo ejecuta Iniciar_Panel_Builder.bat. Revisa paquetes y abre la app en el navegador.
source("instalar_paquetes.R")
shiny::runApp(".", launch.browser = TRUE)
