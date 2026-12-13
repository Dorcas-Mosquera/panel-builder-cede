# Instala (solo una vez, con internet) los paquetes que necesita Panel Builder.
paquetes <- c("shiny", "bslib", "shinyWidgets", "leaflet", "sf", "dplyr",
              "arrow", "openxlsx", "readr", "stringi", "htmltools")
faltan <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltan)) {
  message("Instalando paquetes que faltan: ", paste(faltan, collapse = ", "))
  install.packages(faltan, repos = "https://cloud.r-project.org")
} else {
  message("Todos los paquetes de Panel Builder ya están instalados.")
}
