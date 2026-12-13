# Panel Builder: constructor de paneles socioeconómicos municipales

Panel Builder es una aplicación de escritorio en R y Shiny que permite armar, sin escribir código, paneles de datos municipales de Colombia a partir del Panel Municipal del CEDE de la Universidad de los Andes. La usuaria elige los temas, las variables, los municipios y los años que necesita, revisa su cobertura en un mapa y descarga una base lista para el análisis econométrico.

## Funcionalidades

- Exploración de las variables del Panel Municipal del CEDE por tema (características generales, educación, salud y servicios, conflicto y violencia, buen gobierno, agricultura y tierra), con su descripción en lenguaje claro.
- Selección de municipios y departamentos sobre un mapa interactivo, con indicación de la cobertura de cada variable.
- Exportación del panel a Excel, con una hoja de diccionario de variables, o a CSV, a nivel municipal o agregado por territorio, y aviso de las variables con cobertura parcial.
- Ejecución local en Windows con doble clic, sin necesidad de abrir R.

## Estructura

- `app.R` y `www/`: la aplicación (servidor, interfaz, estilos e interacciones del navegador).
- `insumos/01_preprocesamiento.Rmd`: cuaderno que lee los paneles del CEDE y el marco geoestadístico del DANE, depura las variables y genera la carpeta `data/`.
- `insumos/02_app_shiny.Rmd`: cuaderno que genera el código de la aplicación.
- `instalar_paquetes.R`, `iniciar_app.R` e `Iniciar_Panel_Builder.bat`: instalación de dependencias y arranque.

## Datos

Los datos no se incluyen en este repositorio, porque el Panel Municipal del CEDE se distribuye bajo los términos de uso de la Universidad de los Andes. Para usar la aplicación:

1. Descargue los paneles del CEDE desde su portal oficial, aceptando sus condiciones de uso.
2. Descargue el marco geoestadístico municipal (MGN) del DANE.
3. Ejecute `insumos/01_preprocesamiento.Rmd` para generar la carpeta `data/`. La ruta base se puede definir con la variable de entorno `PANEL_BUILDER_BASE`.

## Requisitos

R 4.3 o posterior y los paquetes shiny, bslib, shinyWidgets, leaflet, sf, dplyr, arrow, openxlsx, readr, stringi y htmltools, que se instalan con `instalar_paquetes.R`.

## Autora

Dorcas Saray Caicedo Mosquera, economista de la Universidad de los Llanos.
[Sitio académico](https://dorcas-mosquera.github.io) | [ORCID](https://orcid.org/0000-0001-7061-5973)
