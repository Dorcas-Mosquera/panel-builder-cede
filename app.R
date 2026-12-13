# =============================================================================
# Panel Builder — Constructor de Paneles Socioeconómicos del CEDE
# Archivo generado por el Notebook 2. Para cambiar la app, edita el notebook
# y vuelve a ejecutarlo (así el código fuente queda en un solo lugar).
# Créditos: Dorcas Saray Caicedo Mosquera - Economista
# =============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(shinyWidgets)
  library(leaflet)
  library(sf)
  library(dplyr)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# -----------------------------------------------------------------------------
# 1. Datos que se cargan al iniciar (livianos). Los paneles pesados (parquet)
#    solo se leen al exportar (lazy loading).
# -----------------------------------------------------------------------------
RUTA_DATA <- "data"
archivos_requeridos <- c("diccionario_maestro.rds", "universo_geografico.rds",
                         "mapa_departamentos.rds", "mapa_municipios.rds",
                         "cobertura_var_mpio.parquet")
faltan <- archivos_requeridos[!file.exists(file.path(RUTA_DATA, archivos_requeridos))]
if (length(faltan)) {
  stop("Faltan archivos en la carpeta 'data': ", paste(faltan, collapse = ", "),
       ". Ejecuta primero el Notebook 1.", call. = FALSE)
}

DICC        <- readRDS(file.path(RUTA_DATA, "diccionario_maestro.rds"))
UNIVERSO    <- readRDS(file.path(RUTA_DATA, "universo_geografico.rds"))
MAPA_DEPTOS <- readRDS(file.path(RUTA_DATA, "mapa_departamentos.rds"))
MAPA_MPIOS  <- readRDS(file.path(RUTA_DATA, "mapa_municipios.rds"))

DEPTOS <- UNIVERSO |>
  group_by(coddepto) |>
  summarise(depto = first(depto), .groups = "drop") |>
  arrange(depto)
NOMBRE_DEPTO <- setNames(DEPTOS$depto, DEPTOS$coddepto)
NOMBRE_MPIO  <- setNames(UNIVERSO$municipio, UNIVERSO$codmpio)

CATEGORIAS <- data.frame(
  panel  = c("generales", "gobierno", "conflicto", "educacion", "agricultura", "salud"),
  nombre = c("Características generales", "Fiscal y buen gobierno", "Conflicto y violencia",
             "Educación", "Agricultura y tierra", "Salud y servicios públicos"),
  icono  = c("city", "landmark", "dove", "graduation-cap", "seedling", "hospital"),
  resumen = c("Población, pobreza, geografía y economía municipal",
              "Ingresos, gastos, regalías y desempeño de las alcaldías",
              "Homicidios, víctimas, desplazamiento y minas antipersonal",
              "Matrícula, docentes, pruebas Saber 11 y educación superior",
              "Área sembrada, producción, rendimiento y crédito agropecuario",
              "Afiliación, estadísticas vitales y servicios públicos"),
  stringsAsFactors = FALSE
)
NOMBRE_CAT <- setNames(CATEGORIAS$nombre, CATEGORIAS$panel)

NIVELES <- c(nacional = "Nacional", departamental = "Departamental", municipal = "Municipal")
PASOS   <- data.frame(n = c(1, 2, 3, 4, 5, 7),
                      etiqueta = c("Alcance", "Territorio", "Periodo", "Categorías", "Variables", "Exportar"))

a_ascii <- function(x) tolower(stringi::stri_trans_general(x, "Latin-ASCII"))

# Cómo se agrega cada variable en los niveles Nacional y Departamental.
#   suma            -> conteos, hectáreas, toneladas, pesos, dicótomas (= nº de municipios con 1)
#   suma_sin_unidad -> el PDF no indica unidad: se suma con advertencia (decisión de la autora)
#   ponderado       -> tasas, porcentajes, índices, rendimientos: promedio ponderado por población
#   no_agregable    -> categóricas: solo disponibles en el nivel Municipal
UNIDADES_PONDERADAS <- c("Porcentaje", "Tasa", "Índice / puntaje", "Toneladas por hectárea",
                         "Cobertura (ver descripción)", "Kilómetros", "Metros")
DICC$metodo <- with(DICC, ifelse(tipo_dato != "Numérica" | unidad_medida == "Categórica", "no_agregable",
                          ifelse(unidad_medida %in% UNIDADES_PONDERADAS, "ponderado",
                          ifelse(unidad_medida %in% c("", "No especificada en el diccionario"), "suma_sin_unidad", "suma"))))
METODO_TEXTO <- c(
  suma            = "Suma de los municipios",
  suma_sin_unidad = "Suma de los municipios (el diccionario no indica la unidad: verifica que sea un conteo)",
  ponderado       = "Promedio ponderado por la población total (pobl_tot) de cada municipio",
  no_agregable    = "No se puede sumar ni promediar: solo disponible en el nivel Municipal"
)
VARIABLE_PESO <- "pobl_tot"   # población total del panel de Características Generales

# Catálogo visible: sin identificadores y sin variables totalmente vacías.
CATALOGO <- DICC |>
  filter(!es_identificador, n_observaciones > 0) |>
  mutate(
    texto_busqueda = a_ascii(paste(variable_amigable, variable_tecnica, etiquetas_busqueda)),
    unidad_corta   = ifelse(unidad_medida %in% c("", "No especificada en el diccionario"),
                            "Unidad no especificada", unidad_medida),
    tipo_mostrar   = ifelse(tipo_dato == "Numérica", "Numérica", "Categórica")
  )
CONTEO_CAT <- table(factor(CATALOGO$panel_origen, levels = CATEGORIAS$panel))

# -----------------------------------------------------------------------------
# 2. Cobertura variable x municipio: se carga una sola vez, al primer uso,
#    y se comparte entre sesiones.
# -----------------------------------------------------------------------------
.cache <- new.env()
cobertura <- function() {
  if (is.null(.cache$cob)) {
    cob <- as.data.frame(arrow::read_parquet(file.path(RUTA_DATA, "cobertura_var_mpio.parquet")))
    .cache$cob     <- cob
    .cache$por_id  <- split(seq_len(nrow(cob)), cob$id_unico)
    .cache$rango   <- data.frame(
      codmpio  = names(tapply(cob$anio_min, cob$codmpio, min)),
      anio_min = as.integer(tapply(cob$anio_min, cob$codmpio, min)),
      anio_max = as.integer(tapply(cob$anio_max, cob$codmpio, max))
    )
  }
  .cache$cob
}
filas_variable <- function(id) { cobertura(); .cache$cob[.cache$por_id[[id]] %||% integer(0), ] }
rango_municipios <- function() { cobertura(); .cache$rango }

# Estado de cobertura de TODAS las variables para un territorio y un periodo.
# completa: todos los municipios tienen datos en todos los años del periodo.
calcular_cobertura <- function(S, a, b) {
  cob <- cobertura()
  sub <- cob[cob$codmpio %in% S, c("id_unico", "anio_min", "anio_max", "anios_faltantes")]
  con_datos <- sub$anio_min <= b & sub$anio_max >= a
  completo  <- sub$anio_min <= a & sub$anio_max >= b
  con_hueco <- which(completo & sub$anios_faltantes != "")
  if (length(con_hueco)) {
    completo[con_hueco] <- !vapply(strsplit(sub$anios_faltantes[con_hueco], ", ", fixed = TRUE),
                                   function(f) any(as.integer(f) >= a & as.integer(f) <= b), logical(1))
  }
  n_datos <- rowsum(as.integer(con_datos), sub$id_unico)
  n_comp  <- rowsum(as.integer(completo), sub$id_unico)
  res <- data.frame(id_unico = CATALOGO$id_unico)
  res$n_datos     <- as.integer(n_datos[match(res$id_unico, rownames(n_datos))])
  res$n_completos <- as.integer(n_comp[match(res$id_unico, rownames(n_comp))])
  res$n_datos[is.na(res$n_datos)] <- 0L
  res$n_completos[is.na(res$n_completos)] <- 0L
  res$estado <- ifelse(res$n_completos >= length(S), "completa",
                       ifelse(res$n_datos == 0, "sin_datos", "parcial"))
  res
}

# Detalle exacto de una variable: años y municipios que quedarían vacíos (NA).
detalle_cobertura <- function(id, S, a, b) {
  f <- filas_variable(id)
  f <- f[f$codmpio %in% S, ]
  falt <- strsplit(f$anios_faltantes, ", ", fixed = TRUE)
  anios <- seq(a, b)
  hay_dato <- vapply(anios, function(y) {
    ok <- f$anio_min <= y & f$anio_max >= y
    if (!any(ok)) return(FALSE)
    sin_hueco <- ok & f$anios_faltantes == ""
    if (any(sin_hueco)) return(TRUE)
    any(!vapply(falt[which(ok)], function(v) as.character(y) %in% v, logical(1)))
  }, logical(1))
  completo <- f$anio_min <= a & f$anio_max >= b &
    vapply(falt, function(v) !any(as.integer(v) >= a & as.integer(v) <= b), logical(1))
  con_datos <- f$codmpio[f$anio_min <= b & f$anio_max >= a]
  list(
    anios = anios, hay_dato = hay_dato,
    anios_vacios = anios[!hay_dato],
    mpios_sin_datos = setdiff(S, con_datos),
    mpios_incompletos = setdiff(intersect(S, con_datos), f$codmpio[completo]),
    completa = length(S) > 0 && all(S %in% f$codmpio[completo])
  )
}

# -----------------------------------------------------------------------------
# 3. Utilidades de texto
# -----------------------------------------------------------------------------
fmt_num <- function(x) formatC(x, big.mark = ".", decimal.mark = ",", format = "d")
fmt_pct <- function(x) paste0(formatC(100 * x, format = "f", digits = 1, decimal.mark = ","), " %")
esc     <- function(x) htmltools::htmlEscape(x, attribute = TRUE)
plural  <- function(n, singular, plural) if (n == 1) singular else plural

compactar_anios <- function(v) {
  v <- sort(unique(as.integer(v)))
  if (!length(v)) return("")
  g <- cumsum(c(1, diff(v) != 1))
  paste(vapply(split(v, g), function(r) {
    if (length(r) == 1) as.character(r) else paste0(r[1], "–", r[length(r)])
  }, character(1)), collapse = ", ")
}

# Municipios de los departamentos elegidos, agrupados por departamento (para la lista).
opciones_mpios <- function(deptos) {
  u <- UNIVERSO[UNIVERSO$coddepto %in% deptos, ]
  if (!nrow(u)) return(list())
  u <- u[order(u$depto, u$municipio), ]
  lapply(split(setNames(u$codmpio, u$municipio), u$depto), as.list)
}

lista_nombres <- function(cods, max = 3) {
  n <- unname(NOMBRE_MPIO[cods]); n[is.na(n)] <- cods[is.na(n)]
  if (length(n) <= max) return(paste(n, collapse = ", "))
  paste0(paste(head(n, max), collapse = ", "), " y ", fmt_num(length(n) - max), " más")
}

frase_categorias <- function(paneles) {
  n <- unname(NOMBRE_CAT[paneles])
  if (length(n) <= 1) return(n)
  paste(paste(head(n, -1), collapse = ", "), "y", tail(n, 1))
}

# Tarjeta de variable como HTML (vectorizado: rápido con cientos de tarjetas).
tarjetas_html <- function(df, carrito, agregado = FALSE) {
  if (!nrow(df)) return("")
  tag_metodo <- if (!agregado) "" else ifelse(df$metodo == "ponderado",
      '<span class="tag tag--metodo" title="Promedio ponderado por población">Promedio ponderado</span>',
    ifelse(df$metodo == "suma_sin_unidad",
      '<span class="tag tag--aviso" title="El diccionario no indica la unidad: verifica que sea un conteo antes de usar el total">Suma (unidad sin confirmar)</span>',
      '<span class="tag tag--metodo" title="Se suman los municipios">Suma</span>'))
  en_panel <- df$id_unico %in% carrito
  badge <- ifelse(df$estado == "completa",
                  '<span class="tag tag--ok">Cobertura completa</span>',
                  '<span class="tag tag--aviso" title="Parte de tu selección quedará con valores vacíos (NA)">Cobertura parcial</span>')
  paste0(
    '<article class="var-card', ifelse(en_panel, " var-card--en-panel", ""), '" aria-labelledby="t-', df$id_unico, '">',
      '<div class="var-card__cabecera">',
        '<h4 class="var-card__titulo" id="t-', df$id_unico, '">', esc(df$variable_amigable), '</h4>',
        '<button type="button" class="btn-ficha" data-accion="ficha" data-id="', df$id_unico,
        '" title="Ver ficha técnica" aria-label="Ver ficha técnica de ', esc(df$variable_amigable), '">i</button>',
      '</div>',
      '<code class="var-card__tecnico">', esc(df$variable_tecnica), '</code>',
      '<div class="var-card__tags">',
        '<span class="tag tag--', df$panel_origen, '">', esc(NOMBRE_CAT[df$panel_origen]), '</span>',
        '<span class="tag">', df$tipo_mostrar, '</span>',
        '<span class="tag">', esc(df$unidad_corta), '</span>', tag_metodo, badge,
      '</div>',
      '<button type="button" class="btn btn-agregar', ifelse(en_panel, " btn-agregar--quitar", " btn-primary"),
      '" data-accion="agregar" data-id="', df$id_unico, '" aria-pressed="', tolower(en_panel),
      '" title="', ifelse(en_panel, "Clic para quitarla de tu panel", "Agregar esta variable a tu panel"), '">',
      ifelse(en_panel, "✓ En tu panel", "+ Agregar al panel"), '</button>',
    '</article>', collapse = "")
}

# -----------------------------------------------------------------------------
# 4. Construcción del panel exportado (lazy loading + joins)
# -----------------------------------------------------------------------------
construir_panel <- function(ids, S, a, b, progreso = function(...) NULL) {
  vars <- DICC[match(ids, DICC$id_unico), ]
  llaves <- c("codmpio", "coddepto", "departamento", "municipio", "ano")
  repetidas <- vars$variable_tecnica[duplicated(vars$variable_tecnica)]
  vars$columna <- ifelse(vars$variable_tecnica %in% c(repetidas, llaves),
                         paste0(vars$variable_tecnica, "__", vars$panel_origen), vars$variable_tecnica)

  # Esqueleto: todas las combinaciones municipio x año seleccionadas
  esqueleto <- UNIVERSO |>
    filter(codmpio %in% S) |>
    transmute(codmpio, coddepto, departamento = depto, municipio) |>
    cross_join(data.frame(ano = seq.int(a, b))) |>
    arrange(codmpio, ano)

  paneles <- unique(vars$panel_origen)
  for (i in seq_along(paneles)) {
    p <- paneles[i]
    v <- vars[vars$panel_origen == p, ]
    progreso(i / (length(paneles) + 1), paste("Leyendo", NOMBRE_CAT[p]))
    datos <- as.data.frame(arrow::read_parquet(file.path(RUTA_DATA, "paneles", paste0(p, ".parquet")),
                                               col_select = c("codmpio", "ano", v$variable_tecnica)))
    # Solo llaves + variables pedidas (evita columnas duplicadas como coddepto en el join)
    datos <- datos[datos$codmpio %in% S & datos$ano >= a & datos$ano <= b,
                   c("codmpio", "ano", v$variable_tecnica), drop = FALSE]
    names(datos)[match(v$variable_tecnica, names(datos))] <- v$columna
    esqueleto <- left_join(esqueleto, datos, by = c("codmpio", "ano"))
  }
  esqueleto <- esqueleto[, c(llaves, vars$columna)]
  list(datos = esqueleto, vars = vars, notas = character(0))
}

# Población de cada municipio para cada año pedido. Si un año no tiene dato
# (antes de 1993 o después de 2023), se usa el año más cercano disponible.
pesos_poblacion <- function(S, anios) {
  pob <- as.data.frame(arrow::read_parquet(file.path(RUTA_DATA, "paneles", "generales.parquet"),
                                           col_select = c("codmpio", "ano", VARIABLE_PESO)))
  pob <- pob[pob$codmpio %in% S & !is.na(pob[[VARIABLE_PESO]]), c("codmpio", "ano", VARIABLE_PESO)]
  por_mpio <- split(pob, pob$codmpio)
  res <- expand.grid(codmpio = S, ano = anios, stringsAsFactors = FALSE)
  res$peso <- NA_real_; res$imputado <- FALSE
  for (m in names(por_mpio)) {
    f <- por_mpio[[m]]; filas <- which(res$codmpio == m)
    cercano <- vapply(res$ano[filas], function(y) which.min(abs(f$ano - y)), integer(1))
    res$peso[filas] <- f[[VARIABLE_PESO]][cercano]
    res$imputado[filas] <- f$ano[cercano] != res$ano[filas]
  }
  res
}

# Agrega el panel municipal a Nacional (por año) o Departamental (por departamento y año).
agregar_panel <- function(res, nivel) {
  datos <- res$datos; vars <- res$vars
  vars_ok <- vars[vars$metodo != "no_agregable", ]
  claves <- if (nivel == "nacional") "ano" else c("coddepto", "departamento", "ano")
  notas <- character(0)

  if (any(vars_ok$metodo == "ponderado")) {
    pw <- pesos_poblacion(unique(datos$codmpio), sort(unique(datos$ano)))
    datos$.peso <- pw$peso[match(paste(datos$codmpio, datos$ano), paste(pw$codmpio, pw$ano))]
    if (any(pw$imputado)) notas <- c(notas, "Para años sin dato de población se usó la población del año más cercano disponible de cada municipio.")
  } else {
    datos$.peso <- NA_real_
  }

  clave <- do.call(paste, c(datos[claves], sep = "\r"))
  grupo <- match(clave, unique(clave))
  salida <- datos[!duplicated(grupo), claves, drop = FALSE]
  salida$n_municipios_territorio <- as.integer(rowsum(rep(1L, nrow(datos)), grupo))

  for (i in seq_len(nrow(vars_ok))) {
    col <- vars_ok$columna[i]; x <- suppressWarnings(as.numeric(datos[[col]]))
    ok <- !is.na(x)
    n  <- as.integer(rowsum(as.integer(ok), grupo))
    if (vars_ok$metodo[i] == "ponderado") {
      okw <- ok & !is.na(datos$.peso) & datos$.peso > 0
      num <- rowsum(ifelse(okw, x * datos$.peso, 0), grupo)
      den <- rowsum(ifelse(okw, datos$.peso, 0), grupo)
      valor <- ifelse(den > 0, num / den, NA_real_)
    } else {
      suma  <- rowsum(ifelse(ok, x, 0), grupo)
      valor <- ifelse(n > 0, suma, NA_real_)
    }
    salida[[col]] <- as.numeric(valor)
    salida[[paste0(col, "__n_mpios")]] <- n
  }
  salida <- salida[order(salida[[claves[1]]], salida$ano), , drop = FALSE]
  rownames(salida) <- NULL

  excluidas <- vars$variable_amigable[vars$metodo == "no_agregable"]
  if (length(excluidas)) notas <- c(notas, paste("No se incluyeron por ser categóricas:", paste(excluidas, collapse = "; ")))
  list(datos = salida, vars = vars_ok, notas = notas)
}

diccionario_export <- function(vars, nivel = "municipal") {
  agregado <- nivel != "municipal"
  data.frame(
    columna            = vars$columna,
    nombre_amigable    = vars$variable_amigable,
    descripcion        = vars$descripcion_larga,
    unidad_medida      = vars$unidad_medida,
    fuente             = vars$fuente,
    categoria          = unname(NOMBRE_CAT[vars$panel_origen]),
    variable_tecnica_original = vars$variable_tecnica,
    disponibilidad_nacional   = paste(vars$anio_inicio, "-", vars$anio_fin),
    metodo_agregacion  = if (agregado) unname(METODO_TEXTO[vars$metodo]) else "Sin agregar (dato municipal)",
    columna_cobertura  = if (agregado) paste0(vars$columna, "__n_mpios") else "",
    stringsAsFactors = FALSE
  )
}

# -----------------------------------------------------------------------------
# 5. Interfaz
# -----------------------------------------------------------------------------
boton_alcance <- function(id, icono, titulo, texto) {
  tags$button(id = id, type = "button", class = "btn action-button opcion-alcance",
              icon(icono, class = "opcion-alcance__icono"),
              span(class = "opcion-alcance__titulo", titulo),
              span(class = "opcion-alcance__texto", texto))
}

tarjeta_categoria <- function(fila, n) {
  tags$button(
    type = "button", class = "cat-card", `data-cat` = fila$panel, `aria-pressed` = "false",
    span(class = "cat-card__check", `aria-hidden` = "true", icon("check")),
    icon(fila$icono, class = "cat-card__icono"),
    span(class = "cat-card__titulo", fila$nombre),
    span(class = "cat-card__texto", fila$resumen),
    span(class = "cat-card__conteo", paste(fmt_num(n), "variables"))
  )
}

acordeon_categoria <- function(fila) {
  conditionalPanel(
    condition = sprintf("input.categorias && input.categorias.indexOf('%s') > -1", fila$panel),
    tags$details(
      class = "acordeon", open = NA,
      tags$summary(icon(fila$icono), textOutput(paste0("titulo_", fila$panel), inline = TRUE)),
      uiOutput(paste0("tarjetas_", fila$panel), class = "grilla-tarjetas")
    )
  )
}

# Cuadrícula decorativa del inicio: representa un panel municipio x año.
celdas_splash <- local({
  set.seed(1122)
  colores <- c("var(--primario)", "var(--acento)", "var(--apoyo)", "var(--alerta)", "var(--fondo-sec)")
  n <- 16 * 9
  lapply(seq_len(n), function(i) {
    span(class = "splash-celda",
         style = sprintf("--d:%dms;--c:%s", sample(0:1400, 1), sample(colores, 1, prob = c(.3, .2, .2, .15, .15))))
  })
})

ui <- page_fluid(
  lang = "es",
  title = "Panel Builder",
  theme = bs_theme(version = 5, bg = "#FDF2EF", fg = "#2E2A3D", primary = "#958BD9",
                   secondary = "#C6B4D9", success = "#2E7D5B", warning = "#B45309",
                   base_font = font_collection("Inter", "Segoe UI", "system-ui", "sans-serif"),
                   heading_font = font_collection("Poppins", "Segoe UI", "system-ui", "sans-serif")),
  tags$head(
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$script(src = "app.js")
  ),
  a(href = "#contenido", class = "saltar-enlace", "Saltar al contenido"),

  # ---- Barra superior ----
  tags$header(
    class = "barra",
    span(class = "barra__marca", "Panel Builder"),
    span(class = "barra__lema", "Datos oficiales del Panel Municipal del CEDE"),
    actionLink("reiniciar", "Empezar de nuevo", class = "barra__reiniciar")
  ),
  conditionalPanel("output.paso >= 1", uiOutput("stepper")),

  tags$main(
    id = "contenido",

    # ---- Paso 0: bienvenida ----
    conditionalPanel(
      "output.paso == 0", class = "paso splash", `data-paso` = "0",
      div(class = "splash__texto",
          h1(class = "splash__titulo", tabindex = "-1", "Panel Builder"),
          p(class = "splash__subtitulo", "Constructor de Paneles Socioeconómicos del CEDE"),
          p(class = "splash__mensaje",
            "Bienvenido/a. Construye tu panel de datos de manera intuitiva, seleccionando el territorio, ",
            "los años y las variables exactas que necesitas para tu análisis. Esta herramienta trabaja ",
            "exclusivamente con datos del CEDE."),
          actionButton("comenzar", "Comenzar a construir", class = "btn-primary btn-grande")),
      div(class = "splash__grafico", `aria-hidden` = "true",
          div(class = "splash-grilla", celdas_splash),
          p(class = "splash__pie",
            sprintf("%s municipios, %s variables en 6 bases temáticas",
                    fmt_num(nrow(UNIVERSO)), fmt_num(nrow(CATALOGO)))))
    ),

    # ---- Paso 1: alcance ----
    conditionalPanel(
      "output.paso == 1", class = "paso", `data-paso` = "1",
      h2(tabindex = "-1", "¿A qué nivel quieres analizar?"),
      p(class = "paso__ayuda", "En Nacional y Departamental los municipios se agregan: se suman los conteos, hectáreas, toneladas y pesos, y las tasas, porcentajes e índices se promedian ponderando por población."),
      div(class = "grilla-alcance",
          boton_alcance("nivel_nacional", "flag", "Nacional", "Un total del país por año"),
          boton_alcance("nivel_departamental", "map", "Departamental", "Un total por departamento y año"),
          boton_alcance("nivel_municipal", "map-pin", "Municipal", "El dato de cada municipio por año"))
    ),

    # ---- Paso 2: territorio ----
    conditionalPanel(
      "output.paso == 2", class = "paso", `data-paso` = "2",
      h2(tabindex = "-1", textOutput("titulo_territorio", inline = TRUE)),
      p(class = "paso__ayuda", textOutput("ayuda_territorio", inline = TRUE)),
      div(class = "territorio",
          div(class = "territorio__mapa", leafletOutput("mapa", height = "560px")),
          div(class = "territorio__panel", uiOutput("panel_territorio"))),
      div(class = "navegacion",
          actionButton("atras_2", "Atrás", class = "btn-secundario"),
          div(class = "navegacion__derecha",
              span(class = "navegacion__pista", textOutput("pista_2", inline = TRUE)),
              actionButton("continuar_2", "Continuar a selección de años", class = "btn-primary")))
    ),

    # ---- Paso 3: periodo ----
    conditionalPanel(
      "output.paso == 3", class = "paso paso--centrado", `data-paso` = "3",
      h2(tabindex = "-1", "Define tu periodo de análisis"),
      p(class = "periodo__rango", `aria-live` = "polite", textOutput("texto_anios", inline = TRUE)),
      div(class = "periodo__slider",
          sliderInput("anios", label = "Años del panel", min = 1990, max = 2024,
                      value = c(1990, 2024), step = 1, sep = "", ticks = FALSE, width = "100%")),
      p(class = "paso__ayuda", textOutput("ayuda_anios", inline = TRUE)),
      div(class = "navegacion",
          actionButton("atras_3", "Atrás", class = "btn-secundario"),
          actionButton("continuar_3", "Continuar a categorías", class = "btn-primary"))
    ),

    # ---- Paso 4: categorías ----
    conditionalPanel(
      "output.paso == 4", class = "paso", `data-paso` = "4",
      h2(tabindex = "-1", "¿Qué temas necesitas?"),
      p(class = "paso__ayuda", "Puedes elegir varias categorías para construir un panel multitemático."),
      div(class = "grilla-categorias", role = "group", `aria-label` = "Categorías temáticas",
          lapply(seq_len(nrow(CATEGORIAS)), function(i) tarjeta_categoria(CATEGORIAS[i, ], CONTEO_CAT[[i]]))),
      p(class = "contador", `aria-live` = "polite", textOutput("contador_categorias", inline = TRUE)),
      div(class = "navegacion",
          actionButton("atras_4", "Atrás", class = "btn-secundario"),
          actionButton("continuar_4", "Ver variables disponibles", class = "btn-primary"))
    ),

    # ---- Paso 5: catálogo + carrito (pantallas 5 y 6) ----
    conditionalPanel(
      "output.paso == 5", class = "paso", `data-paso` = "5",
      div(class = "catalogo-layout",
          div(class = "catalogo",
              h2(tabindex = "-1", "Elige tus variables"),
              div(class = "catalogo__herramientas",
                  div(class = "buscador",
                      icon("magnifying-glass", class = "buscador__icono"),
                      textInput("busqueda", label = NULL, width = "100%",
                                placeholder = "Busca por nombre, tema o palabra clave (ej. mortalidad, docentes, acueducto)")),
                  div(class = "modo-estricto",
                      materialSwitch("modo_estricto", status = "primary", right = TRUE, value = FALSE,
                                     label = "Modo estricto: mostrar solo variables 100 % compatibles"))),
              p(class = "catalogo__resumen", `aria-live` = "polite", textOutput("resumen_catalogo", inline = TRUE)),
              lapply(seq_len(nrow(CATEGORIAS)), function(i) acordeon_categoria(CATEGORIAS[i, ])),
              div(class = "navegacion", actionButton("atras_5", "Cambiar categorías", class = "btn-secundario"))),
          tags$aside(class = "carrito", `aria-label` = "Mi panel", uiOutput("carrito")))
    ),

    # ---- Paso 7: revisión y exportación ----
    conditionalPanel(
      "output.paso == 7", class = "paso paso--angosto", `data-paso` = "7",
      h2(tabindex = "-1", "Revisa y exporta tu panel"),
      uiOutput("resumen_final"),
      div(class = "exportar",
          radioGroupButtons("formato", label = "Formato de descarga",
                            choices = c("Excel (.xlsx)" = "xlsx", "CSV" = "csv"),
                            selected = "xlsx", status = "formato"),
          downloadButton("descargar", "Generar y descargar panel", class = "btn-primary btn-exportar"),
          conditionalPanel("input.formato == 'csv'",
                           downloadButton("descargar_dicc", "Descargar diccionario (CSV)", class = "btn-secundario"),
                           p(class = "paso__ayuda", "En Excel el diccionario va en una hoja aparte. En CSV se descarga como archivo separado."))),
      div(class = "navegacion", actionButton("atras_7", "Volver al catálogo", class = "btn-secundario"))
    )
  ),

  tags$footer(
    class = "pie",
    p("Panel Builder trabaja exclusivamente con datos oficiales del Panel Municipal del CEDE ",
      "(Centro de Estudios sobre Desarrollo Económico, Universidad de los Andes)."),
    p(class = "pie__creditos", "Dorcas Saray Caicedo Mosquera - Economista")
  )
)

# -----------------------------------------------------------------------------
# 6. Servidor
# -----------------------------------------------------------------------------
server <- function(input, output, session) {

  paso <- reactiveVal(0L)
  output$paso <- reactive(paso())
  outputOptions(output, "paso", suspendWhenHidden = FALSE)

  rv <- reactiveValues(nivel = NULL, deptos = character(0), mpios = character(0),
                       carrito = character(0), pendiente = NULL, ficha = NULL,
                       limites = list(), max_paso = 0L, firma = NULL)

  ir_a <- function(n) { paso(as.integer(n)); rv$max_paso <- max(isolate(rv$max_paso), as.integer(n)) }
  habilitar <- function(id, on) session$sendCustomMessage("habilitar", list(id = id, on = isTRUE(on)))

  territorio <- reactive({
    switch(rv$nivel %||% "nacional",
           nacional      = UNIVERSO$codmpio,
           departamental = UNIVERSO$codmpio[UNIVERSO$coddepto %in% rv$deptos],
           municipal     = rv$mpios)
  })
  anios <- reactive(as.integer(input$anios))

  # ---- Navegación general ----
  observeEvent(input$comenzar, ir_a(1))
  observeEvent(input$atras_2, ir_a(1))
  observeEvent(input$atras_3, ir_a(if (identical(rv$nivel, "nacional")) 1 else 2))
  observeEvent(input$atras_4, ir_a(3))
  observeEvent(input$atras_5, ir_a(4))
  observeEvent(input$atras_7, ir_a(5))
  observeEvent(input$continuar_2, { req(length(territorio()) > 0); ir_a(3) })
  observeEvent(input$continuar_3, ir_a(4))
  observeEvent(input$continuar_4, { req(length(input$categorias) > 0); ir_a(5) })

  observeEvent(input$reiniciar, {
    showModal(modalDialog(
      title = "¿Empezar de nuevo?", easyClose = TRUE,
      "Se borrarán el territorio, el periodo y las variables que elegiste.",
      footer = tagList(modalButton("Cancelar"),
                       actionButton("confirmar_reinicio", "Sí, empezar de nuevo", class = "btn-primary"))))
  })
  observeEvent(input$confirmar_reinicio, session$reload())

  output$stepper <- renderUI({
    actual <- paso(); alcanzado <- rv$max_paso
    tags$nav(class = "stepper", `aria-label` = "Pasos del asistente",
      tags$ol(lapply(seq_len(nrow(PASOS)), function(i) {
        n <- PASOS$n[i]
        omitido <- n == 2 && identical(rv$nivel, "nacional")
        estado <- if (n == actual) "actual" else if (n < actual || n <= alcanzado) "hecho" else "pendiente"
        tags$li(class = paste0("stepper__item stepper__item--", estado, if (omitido) " stepper__item--omitido"),
          tags$button(type = "button", class = "stepper__boton", `data-accion` = "ir_paso", `data-id` = n,
                      disabled = if (n > alcanzado || omitido) NA else NULL,
                      `aria-current` = if (n == actual) "step" else NULL,
                      span(class = "stepper__numero", i),
                      span(class = "stepper__etiqueta", if (omitido) "Todo el país" else PASOS$etiqueta[i])))
      })))
  })

  # ---- Paso 1: alcance ----
  elegir_nivel <- function(nivel) {
    if (!identical(rv$nivel, nivel)) { rv$deptos <- character(0); rv$mpios <- character(0) }
    rv$nivel <- nivel
    if (nivel == "nacional") ir_a(3) else ir_a(2)
  }
  observeEvent(input$nivel_nacional, elegir_nivel("nacional"))
  observeEvent(input$nivel_departamental, elegir_nivel("departamental"))
  observeEvent(input$nivel_municipal, elegir_nivel("municipal"))

  # ---- Paso 2: territorio ----
  output$titulo_territorio <- renderText({
    if (identical(rv$nivel, "municipal")) "Elige los municipios" else "Elige los departamentos"
  })
  output$ayuda_territorio <- renderText({
    if (identical(rv$nivel, "municipal")) {
      "Haz clic en un departamento del mapa para ver sus municipios y luego marca los que necesitas. También puedes elegirlos desde las listas."
    } else {
      "Haz clic en los departamentos del mapa para seleccionarlos o quitarlos. También puedes elegirlos desde la lista."
    }
  })

  output$panel_territorio <- renderUI({
    req(rv$nivel %in% c("departamental", "municipal"))
    deptos_ui <- tagList(
      pickerInput("sel_deptos", "Departamentos", choices = setNames(DEPTOS$coddepto, DEPTOS$depto),
                  selected = isolate(rv$deptos), multiple = TRUE, width = "100%",
                  options = pickerOptions(liveSearch = TRUE, noneSelectedText = "Ningún departamento seleccionado",
                                          selectedTextFormat = "count > 2", countSelectedText = "{0} departamentos",
                                          liveSearchPlaceholder = "Buscar departamento")),
      div(class = "botones-rapidos",
          actionButton("todos_deptos", "Seleccionar todos los departamentos", class = "btn-secundario btn-sm"),
          actionButton("limpiar_territorio", "Limpiar selección", class = "btn-texto btn-sm")))
    if (identical(rv$nivel, "municipal")) {
      tagList(deptos_ui,
        pickerInput("sel_mpios", "Municipios", choices = opciones_mpios(isolate(rv$deptos)),
                    selected = isolate(rv$mpios), multiple = TRUE, width = "100%",
                    options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE, selectAllText = "Todos",
                                            deselectAllText = "Ninguno", noneSelectedText = "Elige primero un departamento",
                                            selectedTextFormat = "count > 2", countSelectedText = "{0} municipios",
                                            liveSearchPlaceholder = "Buscar municipio")),
        div(class = "botones-rapidos",
            actionButton("todos_mpios_deptos", "Todos los municipios de estos departamentos", class = "btn-secundario btn-sm"),
            actionButton("todos_mpios_pais", "Todos los municipios del país", class = "btn-secundario btn-sm")),
        uiOutput("chips_territorio"))
    } else {
      tagList(deptos_ui, uiOutput("chips_territorio"))
    }
  })

  # Sincronización lista <-> estado (sin bucles: solo se actualiza si cambia el conjunto)
  observeEvent(input$sel_deptos, ignoreNULL = FALSE, {
    nuevo <- input$sel_deptos %||% character(0)
    if (!setequal(nuevo, rv$deptos)) rv$deptos <- nuevo
  })
  observeEvent(input$sel_mpios, ignoreNULL = FALSE, {
    nuevo <- input$sel_mpios %||% character(0)
    if (!setequal(nuevo, rv$mpios)) rv$mpios <- nuevo
  })
  observeEvent(rv$deptos, ignoreNULL = FALSE, {
    if (!setequal(input$sel_deptos %||% character(0), rv$deptos)) {
      updatePickerInput(session, "sel_deptos", selected = rv$deptos)
    }
    # Municipios: solo los de los departamentos elegidos
    rv$mpios <- rv$mpios[substr(rv$mpios, 1, 2) %in% rv$deptos]
    if (identical(rv$nivel, "municipal")) {
      updatePickerInput(session, "sel_mpios", choices = opciones_mpios(rv$deptos), selected = rv$mpios)
    }
  })
  observeEvent(rv$mpios, ignoreNULL = FALSE, {
    if (!setequal(input$sel_mpios %||% character(0), rv$mpios)) {
      updatePickerInput(session, "sel_mpios", selected = rv$mpios)
    }
  })

  observeEvent(input$todos_deptos, rv$deptos <- DEPTOS$coddepto)
  observeEvent(input$limpiar_territorio, { rv$deptos <- character(0); rv$mpios <- character(0) })
  observeEvent(input$todos_mpios_deptos, rv$mpios <- UNIVERSO$codmpio[UNIVERSO$coddepto %in% rv$deptos])
  observeEvent(input$todos_mpios_pais, { rv$deptos <- DEPTOS$coddepto; rv$mpios <- UNIVERSO$codmpio })

  output$chips_territorio <- renderUI({
    if (identical(rv$nivel, "municipal")) {
      sin_mapa <- setdiff(rv$mpios, MAPA_MPIOS$codmpio)
      tagList(
        p(class = "contador", `aria-live` = "polite",
          sprintf("Municipios seleccionados: %s en %s departamentos", fmt_num(length(rv$mpios)),
                  fmt_num(length(unique(substr(rv$mpios, 1, 2)))))),
        if (length(sin_mapa)) p(class = "nota", icon("circle-info"),
                                if (length(sin_mapa) == 1)
                                  sprintf(" %s no aparece en el mapa (no tiene polígono), pero sí se exporta.", lista_nombres(sin_mapa))
                                else sprintf(" %s no aparecen en el mapa (no tienen polígono), pero sí se exportan.", lista_nombres(sin_mapa))))
    } else {
      tagList(
        p(class = "contador", `aria-live` = "polite", sprintf("Departamentos seleccionados: %d", length(rv$deptos))),
        div(class = "chips", lapply(sort(unname(NOMBRE_DEPTO[rv$deptos])), function(n) {
          cod <- names(NOMBRE_DEPTO)[NOMBRE_DEPTO == n][1]
          span(class = "chip", n,
               tags$button(type = "button", class = "chip__quitar", `data-accion` = "quitar_depto",
                           `data-id` = cod, `aria-label` = paste("Quitar", n), "×"))
        })))
    }
  })

  output$pista_2 <- renderText({
    if (length(territorio()) > 0) "" else if (identical(rv$nivel, "municipal"))
      "Selecciona al menos un municipio para continuar" else "Selecciona al menos un departamento para continuar"
  })
  observe(habilitar("continuar_2", length(territorio()) > 0))

  # ---- Mapa ----
  capa_deptos <- function(mapa, sel, nivel) {
    marcado <- MAPA_DEPTOS$coddepto %in% sel
    relleno <- if (nivel == "municipal") ifelse(marcado, "#E9E1F3", "#C6B4D9") else ifelse(marcado, "#958BD9", "#C6B4D9")
    addPolygons(mapa, data = MAPA_DEPTOS, layerId = paste0("d_", MAPA_DEPTOS$coddepto), group = "deptos",
                fillColor = relleno, fillOpacity = ifelse(marcado, 0.9, 0.55),
                color = "#FFFFFF", weight = 1.2, opacity = 1, label = MAPA_DEPTOS$depto,
                highlightOptions = highlightOptions(fillColor = "#FDDBD2", fillOpacity = 0.95, weight = 2))
  }
  capa_mpios_base <- function(mapa, deptos) {
    m <- MAPA_MPIOS[MAPA_MPIOS$coddepto %in% deptos, ]
    if (!nrow(m)) return(mapa)
    addPolygons(mapa, data = m, layerId = paste0("m_", m$codmpio), group = "mpios",
                fillColor = "#FFFFFF", fillOpacity = 0.75, color = "#B5A0D3", weight = 0.7, opacity = 1,
                label = paste0(m$municipio, " (", m$depto, ")"),
                highlightOptions = highlightOptions(fillColor = "#FDDBD2", fillOpacity = 0.95, weight = 1.5, bringToFront = TRUE))
  }
  capa_mpios_sel <- function(mapa, mpios) {
    m <- MAPA_MPIOS[MAPA_MPIOS$codmpio %in% mpios, ]
    if (!nrow(m)) return(mapa)
    addPolygons(mapa, data = m, layerId = paste0("s_", m$codmpio), group = "mpios_sel",
                fillColor = "#958BD9", fillOpacity = 0.9, color = "#FFFFFF", weight = 0.8, opacity = 1,
                label = paste0(m$municipio, " (seleccionado)"),
                highlightOptions = highlightOptions(fillColor = "#BE90DB", fillOpacity = 1, weight = 1.5))
  }

  output$mapa <- renderLeaflet({
    req(paso() == 2, rv$nivel %in% c("departamental", "municipal"))
    nivel <- rv$nivel
    m <- leaflet(options = leafletOptions(zoomSnap = 0.25, attributionControl = FALSE, minZoom = 4)) |>
      fitBounds(-79.2, -4.3, -66.8, 12.6) |>
      capa_deptos(isolate(rv$deptos), nivel)
    if (nivel == "municipal") m <- m |> capa_mpios_base(isolate(rv$deptos)) |> capa_mpios_sel(isolate(rv$mpios))
    m
  })
  observeEvent(rv$deptos, ignoreInit = TRUE, {
    req(paso() == 2)
    proxy <- leafletProxy("mapa") |> clearGroup("deptos") |> capa_deptos(rv$deptos, rv$nivel)
    if (identical(rv$nivel, "municipal")) {
      proxy |> clearGroup("mpios") |> capa_mpios_base(rv$deptos) |> clearGroup("mpios_sel") |> capa_mpios_sel(rv$mpios)
    }
  })
  observeEvent(rv$mpios, ignoreInit = TRUE, {
    req(paso() == 2, identical(rv$nivel, "municipal"))
    leafletProxy("mapa") |> clearGroup("mpios_sel") |> capa_mpios_sel(rv$mpios)
  })
  observeEvent(input$mapa_shape_click, {
    id <- input$mapa_shape_click$id %||% ""
    tipo <- substr(id, 1, 2); cod <- substring(id, 3)
    alternar <- function(x, v) if (v %in% x) setdiff(x, v) else c(x, v)
    if (tipo == "d_") rv$deptos <- alternar(rv$deptos, cod)
    if (tipo %in% c("m_", "s_")) rv$mpios <- alternar(rv$mpios, cod)
  })

  # ---- Paso 3: periodo dinámico ----
  rango_disponible <- reactive({
    r <- rango_municipios()
    r <- r[r$codmpio %in% territorio(), ]
    if (!nrow(r)) r <- rango_municipios()
    c(min(r$anio_min), max(r$anio_max))
  })
  observeEvent(paso(), {
    req(paso() == 3)
    rg <- rango_disponible()
    valor <- if (!is.null(rv$anios_elegidos)) pmin(pmax(rv$anios_elegidos, rg[1]), rg[2]) else rg
    if (valor[1] > valor[2]) valor <- rg
    updateSliderInput(session, "anios", min = rg[1], max = rg[2], value = valor)
  })
  observeEvent(input$anios, { if (paso() == 3) rv$anios_elegidos <- as.integer(input$anios) })
  output$texto_anios <- renderText(sprintf("Desde %d hasta %d", anios()[1], anios()[2]))
  output$ayuda_anios <- renderText({
    rg <- rango_disponible()
    sprintf("Para tu selección hay datos del CEDE entre %d y %d. La disponibilidad cambia según la variable: lo verás en cada tarjeta.",
            rg[1], rg[2])
  })

  # ---- Paso 4: categorías ----
  output$contador_categorias <- renderText({
    n <- length(input$categorias)
    if (n == 0) "Aún no has elegido categorías" else if (n == 1) "Has seleccionado 1 categoría" else
      sprintf("Has seleccionado %d categorías", n)
  })
  observe(habilitar("continuar_4", length(input$categorias) > 0))

  # ---- Paso 5: catálogo ----
  cob_sel <- reactive({
    req(paso() %in% c(5, 7), length(territorio()) > 0)
    calcular_cobertura(territorio(), anios()[1], anios()[2])
  })
  busqueda <- debounce(reactive(input$busqueda %||% ""), 250)

  catalogo_filtrado <- reactive({
    df <- CATALOGO[CATALOGO$panel_origen %in% (input$categorias %||% character(0)), ]
    df$estado <- cob_sel()$estado[match(df$id_unico, cob_sel()$id_unico)]
    df <- df[df$estado != "sin_datos", ]
    if (!identical(rv$nivel, "municipal")) df <- df[df$metodo != "no_agregable", ]
    if (isTRUE(input$modo_estricto)) df <- df[df$estado == "completa", ]
    palabras <- strsplit(a_ascii(trimws(busqueda())), "\\s+")[[1]]
    palabras <- palabras[nchar(palabras) > 0]
    for (w in palabras) df <- df[grepl(w, df$texto_busqueda, fixed = TRUE), ]
    df
  })
  observeEvent(list(busqueda(), input$modo_estricto, input$categorias), rv$limites <- list())

  output$resumen_catalogo <- renderText({
    n <- nrow(catalogo_filtrado())
    base <- sprintf("%s %s para %s, %d–%d.", fmt_num(n), plural(n, "variable disponible", "variables disponibles"),
                    etiqueta_territorio(), anios()[1], anios()[2])
    if (identical(rv$nivel, "municipal")) base else
      paste(base, "Las variables categóricas no aparecen porque no se pueden sumar ni promediar.")
  })

  lapply(CATEGORIAS$panel, function(pan) {
    output[[paste0("titulo_", pan)]] <- renderText({
      n <- sum(catalogo_filtrado()$panel_origen == pan)
      sprintf("%s (%s %s)", NOMBRE_CAT[[pan]], fmt_num(n), plural(n, "variable disponible", "variables disponibles"))
    })
    output[[paste0("tarjetas_", pan)]] <- renderUI({
      df <- catalogo_filtrado(); df <- df[df$panel_origen == pan, ]
      if (!nrow(df)) {
        return(p(class = "vacio", "Ninguna variable de esta categoría cumple los filtros. Prueba otra palabra, desactiva el modo estricto o amplía el periodo."))
      }
      limite <- rv$limites[[pan]] %||% 24
      visibles <- head(df, limite)
      tagList(
        HTML(tarjetas_html(visibles, rv$carrito, agregado = !identical(rv$nivel, "municipal"))),
        if (nrow(df) > limite) div(class = "mostrar-mas",
          tags$button(type = "button", class = "btn btn-secundario", `data-accion` = "mas", `data-id` = pan,
                      sprintf("Mostrar más (%s de %s)", fmt_num(limite), fmt_num(nrow(df))))))
    })
  })

  etiqueta_territorio <- reactive({
    S <- territorio()
    switch(rv$nivel %||% "nacional",
      nacional = "todo el país",
      departamental = if (length(rv$deptos) == 1) NOMBRE_DEPTO[[rv$deptos]] else sprintf("%d departamentos", length(rv$deptos)),
      municipal = if (length(S) == 1) NOMBRE_MPIO[[S]] else sprintf("%s municipios", fmt_num(length(S))))
  })

  # Aviso de persistencia: el carrito se conserva, pero se revalida con la nueva selección
  observeEvent(paso(), {
    req(paso() == 5, length(rv$carrito) > 0)
    firma <- paste(paste(sort(territorio()), collapse = ","), anios()[1], anios()[2])
    if (!identical(firma, rv$firma) && !is.null(rv$firma)) {
      est <- cob_sel()$estado[match(rv$carrito, cob_sel()$id_unico)]
      n <- sum(est != "completa", na.rm = TRUE)
      if (n > 0) showNotification(type = "warning", duration = 10,
        sprintf("Cambiaste el territorio o el periodo: %d variable(s) de tu panel ya no tienen cobertura completa (marcadas con ⚠). Se exportarán con valores vacíos (NA) donde falten datos.", n))
    }
    rv$firma <- firma
  })

  # ---- Acciones desde tarjetas, carrito, stepper y chips ----
  observeEvent(input$accion_var, {
    acc <- input$accion_var$accion; id <- input$accion_var$id
    switch(acc,
      ficha        = mostrar_ficha(id),
      agregar      = if (id %in% rv$carrito) quitar(id) else intentar_agregar(id),
      quitar       = quitar(id),
      mas          = { lim <- rv$limites; lim[[id]] <- (lim[[id]] %||% 24) + 24; rv$limites <- lim },
      quitar_depto = rv$deptos <- setdiff(rv$deptos, id),
      ir_paso      = { n <- as.integer(id); if (n <= rv$max_paso) ir_a(n) }
    )
  })

  agregar <- function(id) {
    if (!id %in% rv$carrito) rv$carrito <- c(rv$carrito, id)
    showNotification(paste("Agregada a tu panel:", DICC$variable_amigable[DICC$id_unico == id]), duration = 3)
  }
  quitar <- function(id) rv$carrito <- setdiff(rv$carrito, id)

  mensaje_vacios <- function(id, det, en_panel = FALSE) {
    nombre <- DICC$variable_amigable[DICC$id_unico == id]
    S <- territorio(); partes <- character(0)
    if (length(det$mpios_sin_datos)) {
      partes <- c(partes, if (length(S) == 1)
        sprintf("no tiene datos para %s en el periodo elegido", lista_nombres(det$mpios_sin_datos))
      else sprintf("no tiene datos para %s de tus %s municipios (%s)", fmt_num(length(det$mpios_sin_datos)),
                   fmt_num(length(S)), lista_nombres(det$mpios_sin_datos)))
    }
    if (length(det$anios_vacios)) {
      ultimo <- max(det$anios[det$hay_dato], -Inf)
      partes <- c(partes, if (is.finite(ultimo) && all(det$anios_vacios > ultimo))
        sprintf("solo tiene datos hasta %d, así que %s %s", ultimo, compactar_anios(det$anios_vacios),
                plural(length(det$anios_vacios), "quedará vacío", "quedarán vacíos"))
      else sprintf("no tiene datos en %s", compactar_anios(det$anios_vacios)))
    }
    if (length(det$mpios_incompletos)) {
      partes <- c(partes, sprintf("en %s municipio(s) solo cubre parte del periodo", fmt_num(length(det$mpios_incompletos))))
    }
    cierre <- if (en_panel) "Esos campos quedarán vacíos (NA) en tu panel." else "Si la agregas, esos campos quedarán vacíos (NA)."
    sprintf("Ojo: la variable «%s» %s. %s", nombre, paste(partes, collapse = "; "), cierre)
  }

  intentar_agregar <- function(id) {
    det <- detalle_cobertura(id, territorio(), anios()[1], anios()[2])
    if (det$completa) return(agregar(id))
    rv$pendiente <- id
    showModal(modalDialog(
      title = "Esta variable tendrá vacíos", easyClose = TRUE,
      p(icon("triangle-exclamation", class = "texto-aviso"), " ", mensaje_vacios(id, det)),
      p("¿Deseas agregarla de todas formas?"),
      footer = tagList(modalButton("No, cancelar"),
                       actionButton("confirmar_agregar", "Sí, agregar", class = "btn-primary"))))
  }
  observeEvent(input$confirmar_agregar, { removeModal(); req(rv$pendiente); agregar(rv$pendiente); rv$pendiente <- NULL })

  # ---- Ficha técnica (botón "i") ----
  mostrar_ficha <- function(id) {
    v <- DICC[DICC$id_unico == id, ]
    S <- territorio(); a <- anios()[1]; b <- anios()[2]
    det <- detalle_cobertura(id, S, a, b)
    en_panel <- id %in% rv$carrito
    rv$ficha <- id

    linea_tiempo <- div(class = "linea-tiempo", role = "img",
      `aria-label` = if (length(det$anios_vacios)) paste("Años sin datos en tu selección:", compactar_anios(det$anios_vacios))
                     else "Todos los años del periodo tienen datos",
      lapply(seq_along(det$anios), function(i) span(
        class = paste("lt-anio", if (det$hay_dato[i]) "lt-anio--dato" else "lt-anio--vacio"),
        title = paste(det$anios[i], if (det$hay_dato[i]) "con datos" else "sin datos"))))

    validacion_geo <- if (!length(det$mpios_sin_datos) && !length(det$mpios_incompletos)) {
      div(class = "validacion validacion--ok", icon("circle-check"),
          if (length(S) == 1) sprintf(" Cubre el municipio de %s.", NOMBRE_MPIO[[S]])
          else sprintf(" Cubre los %s municipios de tu selección.", fmt_num(length(S))))
    } else {
      div(class = "validacion validacion--aviso", icon("triangle-exclamation"), " ", mensaje_vacios(id, det, en_panel))
    }

    showModal(modalDialog(
      size = "l", easyClose = TRUE,
      title = div(class = "ficha__titulo",
                  div(h3(v$variable_amigable), code(v$variable_tecnica)),
                  tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal", `aria-label` = "Cerrar")),
      div(class = "ficha",
          div(class = "ficha__seccion", h4(icon("circle-info"), " Para qué sirve"),
              p(if (nzchar(v$descripcion_larga)) v$descripcion_larga else "Sin descripción en el diccionario del CEDE.")),
          div(class = "ficha__seccion", h4(icon("calendar"), " Periodo"),
              p(sprintf("Disponible entre %d y %d a nivel nacional.", v$anio_inicio, v$anio_fin),
                if (nzchar(v$lista_anios_faltantes)) sprintf(" Años sin datos en ningún municipio: %s.",
                                                             compactar_anios(as.integer(strsplit(v$lista_anios_faltantes, ", ")[[1]])))),
              p(class = "ficha__sub", sprintf("Tu periodo %d–%d en tu selección:", a, b)),
              linea_tiempo,
              div(class = "leyenda", span(class = "lt-anio lt-anio--dato"), " Con datos ",
                  span(class = "lt-anio lt-anio--vacio"), " Sin datos")),
          div(class = "ficha__seccion", h4(icon("map"), " Territorio"),
              p(sprintf("Tiene datos en el %s de los municipios del país (%s de %s) y en %d departamentos.",
                        fmt_pct(v$pct_municipios), fmt_num(v$n_municipios), fmt_num(nrow(UNIVERSO)), v$n_departamentos)),
              validacion_geo),
          if (!identical(rv$nivel, "municipal")) div(class = "ficha__seccion", h4(icon("layer-group"), " Cómo se agrega"),
              p(sprintf("Nivel %s: %s.", NIVELES[[rv$nivel]], METODO_TEXTO[[v$metodo]]))),
          div(class = "ficha__seccion ficha__seccion--doble",
              div(h4(icon("landmark"), " Fuente"), p(v$fuente %||% "")),
              div(h4(icon("ruler"), " Unidad"), p(v$unidad_medida %||% "")))),
      footer = actionButton("agregar_ficha", if (en_panel) "Quitar de mi panel" else "+ Agregar al panel",
                            class = if (en_panel) "btn-secundario" else "btn-primary btn-grande")
    ))
  }
  observeEvent(input$agregar_ficha, {
    id <- rv$ficha; req(id); removeModal()
    if (id %in% rv$carrito) quitar(id) else intentar_agregar(id)
  })

  # ---- Carrito (pantalla 6) ----
  output$carrito <- renderUI({
    ids <- rv$carrito
    est <- if (paso() %in% c(5, 7) && length(ids)) cob_sel()$estado[match(ids, cob_sel()$id_unico)] else rep("completa", length(ids))
    vars <- DICC[match(ids, DICC$id_unico), ]
    cabecera <- h3(class = "carrito__titulo", `aria-live` = "polite",
                   sprintf("Mi panel: %d variable%s seleccionada%s", length(ids),
                           if (length(ids) == 1) "" else "s", if (length(ids) == 1) "" else "s"))
    if (!length(ids)) {
      return(tagList(cabecera, p(class = "vacio", "Aún no has agregado variables. Usa «+ Agregar al panel» en las tarjetas."),
                     actionButton("ir_revision", "Revisar y exportar panel", class = "btn-exportar", disabled = NA)))
    }
    grupos <- split(seq_along(ids), factor(vars$panel_origen, levels = CATEGORIAS$panel), drop = TRUE)
    tagList(
      cabecera,
      lapply(names(grupos), function(pan) {
        idx <- grupos[[pan]]
        div(class = "carrito__grupo",
            h4(sprintf("%s (%d)", NOMBRE_CAT[[pan]], length(idx))),
            lapply(idx, function(i) div(class = "pildora",
              if (!identical(est[i], "completa"))
                span(class = "pildora__aviso", role = "img", title = "Tendrá valores vacíos (NA) para parte de tu selección",
                     `aria-label` = "Advertencia: tendrá valores vacíos", icon("triangle-exclamation")),
              span(class = "pildora__nombre", title = vars$variable_amigable[i], vars$variable_amigable[i]),
              tags$button(type = "button", class = "pildora__quitar", `data-accion` = "quitar", `data-id` = ids[i],
                          `aria-label` = paste("Quitar", vars$variable_amigable[i]), title = "Quitar", "×"))))
      }),
      actionButton("ir_revision", "Revisar y exportar panel", class = "btn-exportar")
    )
  })
  observeEvent(input$ir_revision, { req(length(rv$carrito) > 0); ir_a(7) })

  # ---- Paso 7: revisión final ----
  output$resumen_final <- renderUI({
    req(paso() == 7)
    ids <- rv$carrito; S <- territorio(); a <- anios()[1]; b <- anios()[2]
    if (!length(ids)) return(p(class = "vacio", "Tu panel está vacío. Vuelve al catálogo para agregar variables."))
    vars <- DICC[match(ids, DICC$id_unico), ]
    cats <- unique(vars$panel_origen)
    est  <- cob_sel()$estado[match(ids, cob_sel()$id_unico)]
    territorio_txt <- switch(rv$nivel,
      nacional = sprintf("Cubre todo el país (%d departamentos y %s municipios)", nrow(DEPTOS), fmt_num(length(S))),
      departamental = sprintf("Cubre %d departamento%s (%s municipios)", length(rv$deptos),
                              if (length(rv$deptos) == 1) "" else "s", fmt_num(length(S))),
      municipal = sprintf("Cubre %d departamento%s y %s municipio%s seleccionado%s",
                          length(unique(substr(S, 1, 2))), if (length(unique(substr(S, 1, 2))) == 1) "" else "s",
                          fmt_num(length(S)), if (length(S) == 1) "" else "s", if (length(S) == 1) "" else "s"))
    alertas <- lapply(cats, function(pan) {
      n <- sum(vars$panel_origen == pan & est != "completa", na.rm = TRUE)
      if (n == 0) return(NULL)
      tags$li(if (n == 1)
        sprintf("1 de tus variables de %s no tiene datos completos para tu selección. Se llenará con valores vacíos (NA) donde falten datos.", NOMBRE_CAT[[pan]])
      else sprintf("%d de tus variables de %s no tienen datos completos para tu selección. Se llenarán con valores vacíos (NA) donde falten datos.", n, NOMBRE_CAT[[pan]]))
    })
    alertas <- Filter(Negate(is.null), alertas)
    agregado <- !identical(rv$nivel, "municipal")
    n_anios <- b - a + 1
    vars_ok <- if (agregado) vars[vars$metodo != "no_agregable", ] else vars
    filas <- switch(rv$nivel, nacional = n_anios, departamental = length(unique(substr(S, 1, 2))) * n_anios, length(S) * n_anios)
    descripcion_filas <- switch(rv$nivel,
      nacional = sprintf("El archivo tendrá %s filas (una por año). Columnas: año, municipios del territorio y, por cada variable, su total o promedio y cuántos municipios aportaron dato (columna __n_mpios).", fmt_num(filas)),
      departamental = sprintf("El archivo tendrá %s filas (departamento × año). Columnas: código y nombre del departamento, año, municipios del territorio y, por cada variable, su total o promedio y cuántos municipios aportaron dato (columna __n_mpios).", fmt_num(filas)),
      sprintf("El archivo tendrá %s filas (municipio × año) y %d columnas: código DANE, departamento, municipio, año y tus variables.", fmt_num(filas), 5 + length(ids)))
    if (agregado) {
      categoricas <- vars$variable_amigable[vars$metodo == "no_agregable"]
      sin_unidad  <- vars_ok$variable_amigable[vars_ok$metodo == "suma_sin_unidad"]
      if (length(categoricas)) alertas <- c(alertas, list(tags$li(
        sprintf("No se incluirán por ser categóricas (no se pueden sumar ni promediar): %s.", paste(categoricas, collapse = "; ")))))
      if (length(sin_unidad)) alertas <- c(alertas, list(tags$li(
        sprintf("Se sumarán sin unidad confirmada en el diccionario (verifica que sean conteos): %s.", paste(sin_unidad, collapse = "; ")))))
    }
    tagList(
      p(class = "resumen-final__texto",
        sprintf("Estás a punto de construir un panel con %d variable%s de %d categoría%s (%s). %s, para el periodo %d–%d.",
                length(ids), if (length(ids) == 1) "" else "s", length(cats), if (length(cats) == 1) "" else "s",
                frase_categorias(cats), territorio_txt, a, b)),
      p(class = "paso__ayuda", descripcion_filas),
      if (agregado) p(class = "paso__ayuda",
        "Cómo se agrega: los conteos, hectáreas, toneladas y pesos se suman; las tasas, porcentajes, índices y rendimientos se promedian ponderando por la población de cada municipio."),
      if (length(alertas)) div(class = "validacion validacion--aviso", role = "alert",
                               h4(icon("triangle-exclamation"), " Advertencia"), tags$ul(alertas))
      else div(class = "validacion validacion--ok", icon("circle-check"), " Todas tus variables tienen cobertura completa."),
      tags$details(class = "acordeon", tags$summary("Ver las variables de tu panel"),
                   tags$ul(class = "lista-final", lapply(seq_along(ids), function(i)
                     tags$li(vars$variable_amigable[i], " ", code(vars$variable_tecnica[i]),
                             if (agregado) span(class = "nota", paste0(" (", METODO_TEXTO[[vars$metodo[i]]], ")")))))))
  })

  nombre_archivo <- function(ext) sprintf("Panel_CEDE_%s_%d-%d.%s", NIVELES[[rv$nivel %||% "nacional"]], anios()[1], anios()[2], ext)

  output$descargar <- downloadHandler(
    filename = function() nombre_archivo(input$formato),
    content = function(file) {
      withProgress(message = "Estamos cruzando tus variables con las bases del CEDE. Esto puede tardar unos segundos…", value = 0, {
        res <- construir_panel(rv$carrito, territorio(), anios()[1], anios()[2],
                               progreso = function(v, d) setProgress(v, detail = d))
        if (!identical(rv$nivel, "municipal")) {
          setProgress(0.9, detail = "Agregando los municipios")
          res <- agregar_panel(res, rv$nivel)
        }
        dicc <- diccionario_export(res$vars, rv$nivel)
        setProgress(0.95, detail = "Escribiendo el archivo")
        if (input$formato == "xlsx") {
          wb <- openxlsx::createWorkbook()
          estilo <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#C6B4D9", border = "bottom")
          openxlsx::addWorksheet(wb, "Panel")
          openxlsx::writeData(wb, "Panel", res$datos, headerStyle = estilo, keepNA = FALSE)
          openxlsx::freezePane(wb, "Panel", firstRow = TRUE, firstCol = FALSE)
          openxlsx::addWorksheet(wb, "Diccionario")
          openxlsx::writeData(wb, "Diccionario", dicc, headerStyle = estilo)
          openxlsx::setColWidths(wb, "Diccionario", cols = 1:ncol(dicc), widths = c(28, 40, 80, 24, 30, 26, 28, 18, 50, 30))
          openxlsx::addWorksheet(wb, "Acerca de")
          openxlsx::writeData(wb, "Acerca de", data.frame(
            Campo = c("Generado con", "Fecha", "Nivel", "Territorio", "Periodo", "Fuente", "Créditos",
                      if (!identical(rv$nivel, "municipal")) c("Agregación", "Columnas __n_mpios"),
                      rep("Nota", length(res$notas))),
            Valor = c("Panel Builder", format(Sys.time(), "%Y-%m-%d %H:%M"), NIVELES[[rv$nivel]],
                      etiqueta_territorio(), paste(anios(), collapse = "–"),
                      "Panel Municipal del CEDE (Universidad de los Andes)", "Dorcas Saray Caicedo Mosquera - Economista",
                      if (!identical(rv$nivel, "municipal")) c(
                        "Conteos, hectáreas, toneladas y pesos: suma de municipios. Tasas, porcentajes, índices y rendimientos: promedio ponderado por población (pobl_tot).",
                        "Número de municipios con dato que aportan al total o promedio de cada año. Compáralo con n_municipios_territorio para saber si el total está completo."),
                      res$notas)),
            headerStyle = estilo)
          openxlsx::setColWidths(wb, "Acerca de", cols = 1:2, widths = c(20, 110))
          openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
        } else {
          readr::write_excel_csv(res$datos, file, na = "")
        }
        setProgress(1)
      })
    }
  )
  output$descargar_dicc <- downloadHandler(
    filename = function() sub("\\.csv$", "_diccionario.csv", nombre_archivo("csv")),
    content = function(file) {
      vars <- DICC[match(rv$carrito, DICC$id_unico), ]
      repetidas <- vars$variable_tecnica[duplicated(vars$variable_tecnica)]
      vars$columna <- ifelse(vars$variable_tecnica %in% c(repetidas, "codmpio", "coddepto", "departamento", "municipio", "ano"),
                             paste0(vars$variable_tecnica, "__", vars$panel_origen), vars$variable_tecnica)
      if (!identical(rv$nivel, "municipal")) vars <- vars[vars$metodo != "no_agregable", ]
      readr::write_excel_csv(diccionario_export(vars, rv$nivel), file, na = "")
    }
  )
}

shinyApp(ui, server)
