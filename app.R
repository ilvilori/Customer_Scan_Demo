# app.R — Customer Scan
# Orden de pestañas: Valor Clientes, Pirámide, Comportamiento, Experiencia y
# Fidelización, Captación, Contactabilidad, Simulación Valor.
#
# Lee data_retail_farmaceutico.xlsx (debe estar en la misma carpeta / repo que
# este archivo). Cada vista tiene sus propios filtros, así que pueden abrir con
# valores por defecto distintos.

#shiny::runApp("app_imp.R")
#install.packages("rsconnect")
#install.packages("usethis")
#writeManifest()
library(shiny)
library(bslib)
library(dplyr)
library(readxl)
library(plotly)
library(scales)
library(wordcloud)

# ---------- datos ----------
ARCHIVO_DATOS <- "data_retail_farmaceutico.xlsx"

datos <- read_excel(ARCHIVO_DATOS, sheet = "data_vista1") |>
  select(
    Annual, Tier, Ventas, Margen_Bruto_Porc, Margen_Bruto_USD, Margen_Neto_USD, Clientes,
    Compra_anual, Frecuencia, Pdtos_compra, Ticket_Prom,
    Marg_Cli_USD, Marg_Cli_Porc, Precio_prom = Precio_prom_pdtos_cli,
    Pago_CD, Pago_OFP, NPS, Recompra, Cuali_NPS,
    Contactable, Mail, WSP,
    Clientes_Nuevos, Clientes_Nuevos_Porc,
    Ventas_USD_Nuevos = `Ventas.USD_Clientes_Nuevos`,
    Ventas_Porc_Nuevos = `Ventas.Porc_Clientes_Nuevos`,
    Recompra_Nuevos,
    Rent_Neto_Cli_USD, Rent_Neto_Cli_Porc, Mix_Cat_Cli, Cross_Sell_Rate,
    Penet_A, Penet_B, Penet_C,
    Mix_Ventas_A, Mix_Ventas_B, Mix_Ventas_C,
    Clientes_Perdidos, Fact_Perdida_USD, Fact_Perdida_Porc
  ) |>
  mutate(Tier = as.character(Tier))

# Hoja "categorias" del mismo archivo: ventas, márgenes y clientes compradores por
# categoría, año y Tier (se usa en la Parte 3 de Comportamiento)
nombres_cat <- c("Categoría A" = "A", "Categoría B" = "B", "Categoría C" = "C")
categorias <- read_excel(ARCHIVO_DATOS, sheet = "categorias") |>
  mutate(Tier = as.character(Tier),
         Cat_Corta = factor(unname(nombres_cat[Categoria]), levels = unname(nombres_cat)))

# Hojas de valoración de clientes (Customer Equity, metodología CBCV):
# - valoracion: CLV, CAC y Customer Equity por año y Tier
# - valoracion_escenarios: próximo año en escenarios pesimista, neutro y optimista
# - ingresos_cohortes: ventas por cohorte de clientes (real y proyectado)
valoracion <- read_excel(ARCHIVO_DATOS, sheet = "valoracion") |> mutate(Tier = as.character(Tier))
escenarios <- read_excel(ARCHIVO_DATOS, sheet = "valoracion_escenarios") |> mutate(Tier = as.character(Tier))
cohortes   <- read_excel(ARCHIVO_DATOS, sheet = "ingresos_cohortes") |>
  mutate(Tier = as.character(Tier), customer_cohort = as.character(customer_cohort))

# 2021 está en los datos solo como base para calcular las variaciones de 2022:
# no aparece en los filtros de año ni en la serie de Captación.
ANIOS_SOLO_COMPARACION <- 2021
anios <- sort(setdiff(unique(datos$Annual), ANIOS_SOLO_COMPARACION))

# Año con el que abren todas las pestañas que tienen filtro de año
ANIO_INICIAL <- 2024

paleta_tier <- c("1" = "#2B5F5A", "2" = "#1C2D42", "3" = "#C98A3B", "4" = "#B4483A")

fmt_usd  <- function(x) scales::dollar(x, accuracy = 1, scale_cut = scales::cut_short_scale())
fmt_usd2 <- function(x) scales::dollar(x, accuracy = 0.01)
fmt_pct  <- function(x) scales::percent(x, accuracy = 0.1)
fmt_n    <- function(x) format(round(x), big.mark = ",")
fmt_dec  <- function(x) formatC(x, format = "f", digits = 2)
# Formatos de los gráficos de barras: como máximo 1 decimal
fmt_usd1 <- function(x) scales::dollar(x, accuracy = 0.1, scale_cut = scales::cut_short_scale())
fmt_dec1 <- function(x) formatC(x, format = "f", digits = 1)
# Encabezados: montos sin decimales
fmt_usd0 <- function(x) scales::dollar(x, accuracy = 1)

# Colores de las tres categorías de producto
paleta_cat <- c("A" = "#6A4C93", "B" = "#3D8FC4", "C" = "#4D5560")  # violeta, azul claro, gris oscuro: no se usan en otros gráficos

# Eje Y de 0 hasta el primer valor "redondo" por encima del máximo, con una
# marca visible en ese tope (así el valor más alto siempre queda dentro del eje).
eje_hasta_max <- function(valores, formato) {
  marcas <- pretty(c(0, max(valores, na.rm = TRUE) * 1.05))
  list(range = c(0, max(marcas)), tickmode = "array", tickvals = marcas, ticktext = formato(marcas))
}

# Variación vs. año anterior con color de semáforo:
# verde si sube más de 0.5%, rojo si baja (menor a 0%), amarillo en otro caso.
COLOR_VERDE    <- "#2E7D32"
COLOR_ROJO     <- "#C62828"
COLOR_AMARILLO <- "#D4A017"

# Color de semáforo para una variación v. modo = "rel" (verde si sube más de 0.5%)
# o "pp" (verde desde UMBRAL_VERDE_PP). invertir = TRUE para indicadores donde
# bajar es bueno (costo comercial, tiempo de conversión).
color_semaforo <- function(v, modo = "rel", invertir = FALSE) {
  if (invertir) v <- -v
  verde <- if (modo == "pp") v >= UMBRAL_VERDE_PP else v > 0.005
  ifelse(verde, COLOR_VERDE, ifelse(v < 0, COLOR_ROJO, COLOR_AMARILLO))
}

variacion_anual <- function(actual, previo, modo = "rel", invertir = FALSE) {
  if (length(previo) == 0 || is.na(previo) || previo == 0) {
    return(tags$span(" (sin año anterior)",
                     style = "font-size: 0.65rem; font-weight: 400; color: var(--bs-secondary-color);"))
  }
  v <- if (modo == "pp") actual - previo else actual / previo - 1
  v <- round(v * 100, 1) / 100   # evita un "-0.0" en rojo
  tags$span(paste0(" (", if (v >= 0) "+" else "", formatC(v * 100, format = "f", digits = 1),
                   if (modo == "pp") " pp" else "%", ")"),
            style = paste0("font-size: 0.8rem; font-weight: 600; color: ",
                           color_semaforo(v, modo, invertir), ";"))
}

# Variación interanual para las etiquetas de los gráficos de barras: texto pequeño
# en color de semáforo, en una línea debajo del valor. modo = "rel" (variación %)
# o "pp" (puntos porcentuales, para indicadores que ya son tasas). Sin año
# anterior devuelve "" (no se muestra nada).
TAM_VAR_GRAFICO <- 8   # tamaño de letra de la variación en los gráficos
# Corte para verde en las variaciones en puntos porcentuales (márgenes % y cross sell):
# verde desde +0.1 pp, amarillo en 0.0 pp, rojo si baja. En variaciones % sigue el 0.5%.
UMBRAL_VERDE_PP <- 0.001

# salto = FALSE devuelve solo la variación, sin la línea en blanco previa
var_html <- function(actual, previo, modo = "rel", salto = TRUE, tam = TAM_VAR_GRAFICO, invertir = FALSE) {
  out <- rep("", length(actual))
  ok <- !is.na(previo) & previo != 0
  if (!any(ok)) return(out)
  v <- if (modo == "pp") actual - previo else actual / previo - 1
  # se redondea a 1 decimal antes de elegir signo y color (evita un "-0.0" en rojo)
  v <- round(v * 100, 1) / 100
  txt <- paste0(ifelse(v >= 0, "+", ""), formatC(v * 100, format = "f", digits = 1),
                if (modo == "pp") " pp" else "%")
  color <- color_semaforo(v, modo, invertir)
  out[ok] <- paste0(if (salto) "<br>" else "", "<span style='font-size:", tam, "px;color:", color[ok], "'>",
                    txt[ok], "</span>")
  out
}

# Tamaños (ajústalos aquí si quieres afinarlos)
ALTO_KPI_V1     <- "63px"   # Vista 1: encabezados
ALTO_GRAFICO_V1 <- "145px"  # Vista 1: gráficos, a un tercio del alto original
ALTO_KPI        <- "64px"   # Vista 2: encabezados (3% menos que los 66px anteriores)
ALTO_GRAFICO    <- "128px"  # Vista 2: gráficos más chicos, para caber sin scroll
ALTO_NUBE       <- "160px"  # Vista 3: nube de palabras (antes 320px), para que la pestaña quepa en una pantalla
COLOR_NUBE_BAJA <- "#E67E22"  # Vista 3: naranja para las palabras menos mencionadas
COLOR_NUBE_ALTA <- "#C62828"  # Vista 3: rojo para las palabras más mencionadas
TAM_TEXTO_PIE   <- 9        # Vista 1: tamaño de letra del Tier y % dentro de cada pie

css_vista2 <- "
  .vb-compacto-v1 .card-body { padding: 0.25rem 0.6rem; }
  .vb-compacto-v1 .value-box-title { font-size: 0.78rem; }
  .vb-compacto-v1 .value-box-value { font-size: 1.4rem; line-height: 1.15; }
  .vb-compacto .card-body { padding: 0.19rem 0.58rem; }
  .vb-compacto .value-box-title { font-size: 0.63rem; }
  .vb-compacto .value-box-value { font-size: 1.12rem; line-height: 1.1; }
  .cmp-card .card-header { padding: 0.2rem 0.6rem; font-size: 0.72rem; }
  .cmp-card .card-body { padding: 0.15rem; }
"

# Encabezados de la Vista 2 (se repiten en las dos partes; el sufijo evita
# ids duplicados en Shiny). Cada uno muestra el total del año y su variación.
kpis_vista2 <- function(sufijo = "") {
  id <- function(x) paste0("v2_", x, sufijo)
  vb <- function(titulo, x) value_box(titulo, uiOutput(id(x)), height = ALTO_KPI, class = "vb-compacto")
  tagList(
    layout_column_wrap(width = 1/4,
                       vb("Clientes", "clientes"),
                       vb("Compra anual promedio cliente", "compra"),
                       vb("Margen bruto promedio cliente USD (%)", "mb_cli"),
                       vb("Margen neto promedio cliente USD (%)", "mn_cli")
    ),
    layout_column_wrap(width = 1/3,
                       vb("Ticket promedio", "ticket"),
                       vb("Pedidos promedio", "pedidos"),
                       vb("Categorías promedio cliente", "categorias")
    )
  )
}

# ---------- Valor de Clientes y Simulación ----------
ALTO_GRAFICO_VC  <- "250px"  # Valor de Clientes: gráficos
ALTO_GRAFICO_SIM <- "215px"  # Simulación: gráficos
TASA_DESCUENTO   <- valoracion$Tasa_Descuento[1]   # WACC Ecuador (hoja parametros_valoracion)
COLOR_ACTUALES   <- "#1C2D42"   # CE de clientes actuales
COLOR_FUTUROS    <- "#9E9E9E"   # CE de clientes futuros
COLOR_SIMULADO   <- "#C98A3B"   # barras del escenario simulado
COLOR_SIM_FUT    <- "#E6C79C"
paleta_cohorte <- c("2021 o antes" = "#1C2D42", "2022" = "#2B5F5A", "2023" = "#5B8C87",
                    "2024" = "#C98A3B", "2025" = "#B4483A")

# Año base de la simulación: el último año real; se proyecta el año siguiente
ANIO_SIM  <- max(valoracion$Annual)
ANIO_PROY <- ANIO_SIM + 1
TIERS     <- c("1", "2", "3", "4")

# Datos base por Tier del año de la simulación (valoracion + ticket y frecuencia)
base_sim <- valoracion |>
  filter(Annual == ANIO_SIM, Tier %in% TIERS) |>
  left_join(datos |> filter(Annual == ANIO_SIM) |> select(Tier, Ticket_Prom, Frecuencia, Ventas),
            by = "Tier") |>
  arrange(Tier)
base_tot <- datos |> filter(Annual == ANIO_SIM, Tier == "Tot")

# Gasto relativo por antigüedad de la cohorte (igual que en el archivo de datos)
factor_edad <- function(edad) ifelse(edad <= 1, 0.85, ifelse(edad == 2, 0.95, 1.05))

# Modelo de un año para un Tier (misma lógica que la hoja valoracion_escenarios):
# dr = cambio de recompra (fracción), dc = cambio de CAC, f = factor de gasto por
# cliente = (1 + cambio ticket) × (1 + cambio frecuencia). Los clientes nuevos
# del próximo año se mantienen iguales a los del año base.
simular_tier <- function(b, dr = 0, dc = 0, f = 1) {
  d   <- TASA_DESCUENTO
  C   <- b$Clientes; N <- b$Clientes_Nuevos
  re0 <- b$Recompra_Existentes; rn0 <- b$Recompra_Nuevos
  re  <- min(max(re0 + dr, 0), 0.99)
  rn  <- min(max(rn0 + dr, 0), 0.99)
  me  <- b$Compra_Cli_Existente * f * b$Margen_Neto_Porc   # margen neto anual cliente existente
  mn  <- b$Compra_Cli_Nuevo * f * b$Margen_Neto_Porc       # margen neto primer año cliente nuevo
  clv_e    <- me * re / (1 + d - re)                       # valor residual cliente existente
  clv_nres <- if (re > 0) rn / re * clv_e else 0           # valor residual de un nuevo tras su primer año
  clv_adq  <- (mn + clv_nres) / (1 + d)                    # valor de un cliente al captarlo
  cac      <- b$CAC_USD * (1 + dc)
  ret  <- (C - N) * re + N * rn
  act  <- ret * clv_e + N * clv_nres
  fut  <- N * (clv_adq - cac) * (1 + d) / d
  # Puente contra el valor de hoy
  clv_e0    <- b$CLV_Existente_USD
  clv_nres0 <- rn0 / re0 * clv_e0
  churn <- (C - ret) * clv_e0
  madur <- N * (clv_e0 - clv_nres0)
  capt  <- N * clv_nres0
  list(Tier = b$Tier, Clientes_Hoy = C, Retenidos = ret, Nuevos = N, Clientes_Proy = ret + N,
       Ventas_Proy = ret * b$Compra_Cli_Existente * f + N * b$Compra_Cli_Nuevo * f,
       Recompra = ret / C, re = re, rn = rn, CAC = cac, Inversion_CAC = N * cac,
       CLV_Existente = clv_e, CLV_Nuevo = clv_adq,
       CE_Act = act, CE_Fut = fut, CE = act + fut,
       CE_Hoy = b$Customer_Equity_USD, CE_Act_Hoy = b$CE_Actuales_USD, CE_Fut_Hoy = b$CE_Futuros_USD,
       P_Churn = -churn, P_Madur = madur, P_Capt = capt,
       P_Param = act - (b$CE_Actuales_USD - churn + madur + capt),
       P_Fut = fut - b$CE_Futuros_USD)
}

# Controles de un grupo (s = "tot" para todos los Tiers, o "1".."4"). Los valores son
# cambios contra el año base; en cada Tier se suman al cambio del grupo "Total".
controles_sim <- function(s) {
  b <- if (s == "tot") NULL else base_sim |> filter(Tier == s)
  et <- function(txt, base) if (is.null(base)) txt else paste0(txt, " · base ", base)
  tagList(
    sliderInput(paste0("sim_rec_", s), et("Recompra (pp)", if (!is.null(b)) fmt_pct(datos$Recompra[datos$Annual == ANIO_SIM & datos$Tier == s])),
                min = -15, max = 15, value = 0, step = 0.5, post = " pp", ticks = FALSE),
    sliderInput(paste0("sim_churn_", s), et("Churn (pp)", if (!is.null(b)) fmt_pct(1 - datos$Recompra[datos$Annual == ANIO_SIM & datos$Tier == s])),
                min = -15, max = 15, value = 0, step = 0.5, post = " pp", ticks = FALSE),
    sliderInput(paste0("sim_cac_", s), et("Costo de adquisición (%)", if (!is.null(b)) fmt_usd2(b$CAC_USD)),
                min = -50, max = 100, value = 0, step = 5, post = "%", ticks = FALSE),
    sliderInput(paste0("sim_ticket_", s), et("Ticket promedio (%)", if (!is.null(b)) fmt_usd2(b$Ticket_Prom)),
                min = -30, max = 30, value = 0, step = 1, post = "%", ticks = FALSE),
    sliderInput(paste0("sim_frec_", s), et("Frecuencia (%)", if (!is.null(b)) fmt_dec1(b$Frecuencia)),
                min = -30, max = 30, value = 0, step = 1, post = "%", ticks = FALSE)
  )
}
GRUPOS_SIM <- c("tot", TIERS)
PARAMS_SIM <- c("rec", "churn", "cac", "ticket", "frec")

css_sim <- "
  .sim-sidebar .form-group { margin-bottom: 0.35rem; }
  .sim-sidebar .control-label { font-size: 0.72rem; margin-bottom: 0; }
  .sim-sidebar .irs--shiny .irs-single { font-size: 0.65rem; }
  .sim-sidebar .accordion-button { padding: 0.4rem 0.7rem; font-size: 0.8rem; }
  .sim-sidebar .accordion-body { padding: 0.4rem 0.6rem; }
  .tabla-sim table { font-size: 0.72rem; margin-bottom: 0; }
  .tabla-sim td, .tabla-sim th { padding: 0.15rem 0.4rem !important; white-space: nowrap; }
"

# Barra superior compacta: pestañas más chicas y en una sola línea, para que el
# logo de Beyond Insights quede siempre a la derecha
css_navbar <- "
  .navbar { padding-top: 0; padding-bottom: 0; min-height: 0; }
  .navbar-brand { font-size: 1rem; padding: 0.3rem 0; margin-right: 0.6rem; }
  .navbar .nav-link { font-size: 0.76rem; padding: 0.55rem 0.5rem !important; white-space: nowrap; }
  @media (min-width: 992px) {
    .navbar-collapse, .navbar-nav { flex-wrap: nowrap; }
    .navbar .nav-item:has(img) { margin-left: auto; flex-shrink: 0; }
  }
  @media (min-width: 992px) and (max-width: 1180px) {
    .navbar-brand { font-size: 0.9rem; margin-right: 0.3rem; }
    .navbar .nav-link { font-size: 0.7rem; padding: 0.55rem 0.35rem !important; }
  }
"

# ---------- UI ----------
# Logo de Beyond Insights (arriba a la derecha, sobre fondo blanco para que el texto
# negro se lea sobre la barra de color). El archivo va en la carpeta "www"
# junto a app.R: www/logo_beyond_insights.png. Si no está, se muestra el nombre en texto.
LOGO_ARCHIVO <- "logo_beyond_insights.png"
ALTO_LOGO    <- "26px"
logo_beyond <- if (file.exists(file.path("www", LOGO_ARCHIVO))) {
  tags$img(src = LOGO_ARCHIVO, alt = "Beyond Insights",
           style = paste0("height: ", ALTO_LOGO, "; width: auto; margin: 0 0 0 6px; padding: 2px 6px;",
                          " background: #FFFFFF; border-radius: 6px;"))
} else {
  tags$span("Beyond Insights", style = "font-weight: 600; margin: 0 8px;")
}

ui <- page_navbar(
  title = "Customer Scan",
  window_title = "Customer Scan | Beyond Insights",
  theme = bs_theme(bootswatch = "materia", primary = "#2B5F5A"),
  header = tags$head(tags$style(HTML(paste(css_vista2, css_sim, css_navbar)))),
  
  # ===== Valor de Clientes =====
  nav_panel("Valor Clientes",
            layout_sidebar(
              sidebar = sidebar(
                title = "Filtros",
                selectInput("anio_vc", "Año", choices = anios, selected = ANIO_INICIAL),
                helpText(paste0("Customer Equity (metodología CBCV): valor presente del margen neto ",
                                "de los clientes actuales más el de los clientes que se captarán, ",
                                "neto del costo de adquisición, descontado a ",
                                fmt_pct(TASA_DESCUENTO), " (WACC Ecuador)."),
                         "En costo de adquisición, bajar es verde.")
              ),
              layout_column_wrap(width = 1/4,
                                 value_box("Customer Equity total (USD)", uiOutput("vc_ce"), height = ALTO_KPI_V1, class = "vb-compacto-v1"),
                                 value_box("Customer Equity por cliente", uiOutput("vc_ce_cli"), height = ALTO_KPI_V1, class = "vb-compacto-v1"),
                                 value_box("Costo de adquisición total (USD)", uiOutput("vc_cac"), height = ALTO_KPI_V1, class = "vb-compacto-v1"),
                                 value_box("Costo de adquisición por cliente nuevo", uiOutput("vc_cac_cli"), height = ALTO_KPI_V1, class = "vb-compacto-v1")
              ),
              layout_column_wrap(width = 1/2,
                                 card(class = "cmp-card", card_header("Customer Equity por Tier: USD y % del total"),
                                      plotlyOutput("vc_graf_ce", height = ALTO_GRAFICO_VC)),
                                 card(class = "cmp-card", card_header("Costo de adquisición por Tier: USD y % del total"),
                                      plotlyOutput("vc_graf_cac", height = ALTO_GRAFICO_VC))
              )
            )
  ),

  # ===== Vista 1 =====
  nav_panel("Pirámide",
            layout_sidebar(
              sidebar = sidebar(
                title = "Filtros",
                selectInput("anio", "Año", choices = anios, selected = ANIO_INICIAL)
              ),
              layout_column_wrap(width = 1/4,
                                 value_box("Ventas", uiOutput("kpi_ventas"), height = ALTO_KPI_V1, class = "vb-compacto-v1"),
                                 value_box("Margen Bruto USD", uiOutput("kpi_margen_bruto"), height = ALTO_KPI_V1, class = "vb-compacto-v1"),
                                 value_box("Margen Neto USD", uiOutput("kpi_margen_neto"), height = ALTO_KPI_V1, class = "vb-compacto-v1"),
                                 value_box("Clientes", uiOutput("kpi_clientes"), height = ALTO_KPI_V1, class = "vb-compacto-v1")
              ),
              layout_column_wrap(width = 1/3,
                                 card(card_header("Ventas y Margen Bruto por Tier"), plotlyOutput("plot_ventas_mbruto", height = ALTO_GRAFICO_V1)),
                                 card(card_header("Ventas y Margen Neto por Tier"), plotlyOutput("plot_ventas_mneto", height = ALTO_GRAFICO_V1)),
                                 card(card_header("Número de Clientes por Tier"), plotlyOutput("plot_clientes", height = ALTO_GRAFICO_V1))
              ),
              layout_column_wrap(width = 1/4,
                                 card(card_header("Share de Clientes"), plotlyOutput("pie_clientes", height = ALTO_GRAFICO_V1)),
                                 card(card_header("Share de Ventas"), plotlyOutput("pie_ventas", height = ALTO_GRAFICO_V1)),
                                 card(card_header("Share de Margen Bruto"), plotlyOutput("pie_margen_bruto", height = ALTO_GRAFICO_V1)),
                                 card(card_header("Share de Margen Neto"), plotlyOutput("pie_margen_neto", height = ALTO_GRAFICO_V1))
              )
            )
  ),

  # ===== Vista 2 =====
  nav_panel("Comportamiento",
            layout_sidebar(
              sidebar = sidebar(
                title = "Filtros",
                selectInput("anio2", "Año", choices = anios, selected = ANIO_INICIAL),
                helpText("Los indicadores superiores muestran el total del año seleccionado.",
                         "Los gráficos comparan los cuatro Tiers frente al total.")
              ),
              navset_pill(
                nav_panel("Parte 1",
                          kpis_vista2(""),
                          layout_column_wrap(width = 1/3,
                                             card(class = "cmp-card", card_header("Número de Clientes por Tier y Total"), plotlyOutput("cmp_clientes", height = ALTO_GRAFICO)),
                                             card(class = "cmp-card", card_header("Compra anual promedio cliente por Tier y Total"), plotlyOutput("cmp_compra", height = ALTO_GRAFICO)),
                                             card(class = "cmp-card", card_header("Margen bruto promedio cliente USD por Tier y Total"), plotlyOutput("cmp_mb_cli_usd", height = ALTO_GRAFICO)),
                                             card(class = "cmp-card", card_header("Margen bruto cliente % por Tier y Total"), plotlyOutput("cmp_mb_cli_pct", height = ALTO_GRAFICO)),
                                             card(class = "cmp-card", card_header("Margen neto promedio cliente USD por Tier y Total"), plotlyOutput("cmp_mn_cli_usd", height = ALTO_GRAFICO)),
                                             card(class = "cmp-card", card_header("Margen neto cliente % por Tier y Total"), plotlyOutput("cmp_mn_cli_pct", height = ALTO_GRAFICO))
                          )
                ),
                nav_panel("Parte 2",
                          kpis_vista2("_b"),
                          layout_column_wrap(width = 1/2,
                                             card(class = "cmp-card", card_header("Pedidos promedio por Tier y Total"), plotlyOutput("cmp_pedidos", height = ALTO_GRAFICO)),
                                             card(class = "cmp-card", card_header("Ticket promedio por Tier y Total"), plotlyOutput("cmp_ticket", height = ALTO_GRAFICO)),
                                             card(class = "cmp-card", card_header("Categorías promedio por cliente por Tier y Total"), plotlyOutput("cmp_categorias", height = ALTO_GRAFICO)),
                                             card(class = "cmp-card", card_header("Cross sell rate por Tier y Total"), plotlyOutput("cmp_cross", height = ALTO_GRAFICO))
                          )
                ),
                nav_panel("Parte 3",
                          kpis_vista2("_c"),
                          layout_column_wrap(width = 1/2,
                                             card(class = "cmp-card", card_header("Mix de categorías (% de ventas) por Tier"), plotlyOutput("cmp_mix_cat", height = ALTO_GRAFICO)),
                                             card(class = "cmp-card", card_header("Penetración de categorías por Tier y Total"), plotlyOutput("cmp_penet", height = ALTO_GRAFICO))
                          ),
                          card(class = "cmp-card", card_header("Rentabilidad neta por categoría: margen neto USD promedio por cliente que compra la categoría, por Tier y Total"),
                               plotlyOutput("cmp_rent_cat_cli", height = ALTO_GRAFICO))
                )
              )
            )
  ),

  # ===== Vista 3 =====
  nav_panel("Experiencia y Fidelización",
            layout_sidebar(
              sidebar = sidebar(
                title = "Filtros",
                selectInput("anio3", "Año", choices = anios, selected = ANIO_INICIAL),
                selectInput("tier_nube", "Tier (nube de palabras)",
                            choices = c("Todos los Tiers" = "Todos", "Tier 1" = "1", "Tier 2" = "2",
                                        "Tier 3" = "3", "Tier 4" = "4"),
                            selected = "Todos"),
                helpText("Los gráficos comparan los cuatro Tiers frente al total.",
                         "Clientes perdidos: compraron el año anterior y no compraron en el año elegido;",
                         "se cuentan en el Tier que tenían el año anterior.",
                         "El filtro de Tier solo aplica a la nube de palabras.")
              ),
              layout_column_wrap(width = 1/2,
                                 card(class = "cmp-card", card_header("NPS total y por Tier"), plotlyOutput("cmp_nps", height = ALTO_GRAFICO)),
                                 card(class = "cmp-card", card_header("Recompra total y por Tier"), plotlyOutput("cmp_recompra", height = ALTO_GRAFICO)),
                                 card(class = "cmp-card", card_header("Clientes perdidos: número y % de los clientes del año anterior"), plotlyOutput("cmp_perdidos", height = ALTO_GRAFICO)),
                                 card(class = "cmp-card", card_header("Facturación perdida USD por Tier y Total"), plotlyOutput("cmp_fact_perdida", height = ALTO_GRAFICO))
              ),
              card(class = "cmp-card", card_header("Comentarios del NPS (nube de palabras)"), plotOutput("nube_nps", height = ALTO_NUBE))
            )
  ),

  # ===== Vista 5 =====
  nav_panel("Captación",
            p("Evolución anual clientes nuevos (Total empresa, sin filtro de año o Tier).",
              style = "color: var(--bs-secondary-color); margin: 4px 0 14px;"),
            layout_column_wrap(width = 1/1,
                               card(class = "cmp-card", card_header("Clientes nuevos: cantidad y % del total"), plotlyOutput("cap_clientes", height = ALTO_GRAFICO))
            ),
            layout_column_wrap(width = 1/2,
                               card(class = "cmp-card", card_header("Ventas de clientes nuevos: USD y % del total"), plotlyOutput("cap_ventas", height = ALTO_GRAFICO)),
                               card(class = "cmp-card", card_header("Recompra de clientes nuevos"), plotlyOutput("cap_recompra", height = ALTO_GRAFICO))
            )
  ),

  # ===== Vista 4 =====
  nav_panel("Contactabilidad",
            layout_sidebar(
              sidebar = sidebar(
                title = "Filtros",
                selectInput("anio4", "Año", choices = anios, selected = ANIO_INICIAL),
                helpText("Los gráficos comparan los cuatro Tiers frente al total.")
              ),
              layout_column_wrap(width = 1/3,
                                 card(class = "cmp-card", card_header("Contactabilidad por Tier"), plotlyOutput("cmp_contactable", height = ALTO_GRAFICO)),
                                 card(class = "cmp-card", card_header("Mail por Tier"), plotlyOutput("cmp_mail", height = ALTO_GRAFICO)),
                                 card(class = "cmp-card", card_header("Whatsapp por Tier"), plotlyOutput("cmp_wsp", height = ALTO_GRAFICO))
              )
            )
  ),

  # ===== Simulación de Valor =====
  nav_panel("Simulación Valor",
            layout_sidebar(
              sidebar = sidebar(
                width = 310, class = "sim-sidebar",
                title = paste0("Parámetros: cambio vs. ", ANIO_SIM),
                actionButton("sim_reset", "Restablecer todo", class = "btn-sm btn-outline-secondary"),
                accordion(
                  id = "acc_sim", open = "Total (todos los Tiers)", multiple = FALSE,
                  accordion_panel("Total (todos los Tiers)", controles_sim("tot")),
                  accordion_panel("Tier 1", controles_sim("1")),
                  accordion_panel("Tier 2", controles_sim("2")),
                  accordion_panel("Tier 3", controles_sim("3")),
                  accordion_panel("Tier 4", controles_sim("4"))
                ),
                helpText("Los cambios de \"Total\" se aplican a todos los Tiers; los de cada Tier se suman a esos.",
                         "Recompra y churn se mueven juntos (churn = 1 − recompra).",
                         "La captación de clientes nuevos se mantiene igual al año base.")
              ),
              layout_column_wrap(width = 1/5,
                                 value_box(paste0("Customer Equity hoy (", ANIO_SIM, ")"), uiOutput("sim_kpi_hoy"), height = ALTO_KPI, class = "vb-compacto"),
                                 value_box(paste0("Customer Equity ", ANIO_PROY, " simulado"), uiOutput("sim_kpi_ce"), height = ALTO_KPI, class = "vb-compacto"),
                                 value_box("Diferencia vs. escenario neutro", uiOutput("sim_kpi_dif"), height = ALTO_KPI, class = "vb-compacto"),
                                 value_box(paste0("Ventas ", ANIO_PROY, " simuladas"), uiOutput("sim_kpi_ventas"), height = ALTO_KPI, class = "vb-compacto"),
                                 value_box(paste0("Clientes ", ANIO_PROY, " simulados"), uiOutput("sim_kpi_clientes"), height = ALTO_KPI, class = "vb-compacto")
              ),
              layout_column_wrap(width = 1/2,
                                 card(class = "cmp-card", card_header(paste0("Customer Equity hoy y en ", ANIO_PROY, " por escenario (clientes actuales + futuros)")),
                                      plotlyOutput("sim_graf_escenarios", height = ALTO_GRAFICO_SIM)),
                                 card(class = "cmp-card", card_header("Customer Equity por Tier: hoy vs. simulado"),
                                      plotlyOutput("sim_graf_tier", height = ALTO_GRAFICO_SIM)),
                                 card(class = "cmp-card", card_header(paste0("Puente del Customer Equity: hoy → ", ANIO_PROY, " simulado")),
                                      plotlyOutput("sim_graf_puente", height = ALTO_GRAFICO_SIM)),
                                 card(class = "cmp-card", card_header(paste0("Ingresos por cohorte de clientes: real y ", ANIO_PROY, " simulado")),
                                      plotlyOutput("sim_graf_cohortes", height = ALTO_GRAFICO_SIM))
              ),
              card(class = "cmp-card tabla-sim", card_header("Parámetros por Tier: base → simulado"),
                   tableOutput("sim_tabla"))
            )
  ),

  # ===== Logo arriba a la derecha =====
  nav_spacer(),
  nav_item(logo_beyond)
)

# ---------- server ----------
server <- function(input, output, session) {
  
  # ================= Vista 1 =================
  datos_anio <- reactive({
    datos |> filter(Annual == input$anio)
  })
  
  total <- reactive({
    datos_anio() |> filter(Tier == "Tot")
  })
  
  por_tier <- reactive({
    datos_anio() |> filter(Tier != "Tot") |> arrange(Tier)
  })
  
  # Fila "Tot" del año anterior (vacía si el año elegido es el primero de la base)
  total_previo <- reactive({
    datos |> filter(Annual == as.numeric(input$anio) - 1, Tier == "Tot")
  })
  
  output$kpi_ventas <- renderUI({
    tagList(fmt_usd(total()$Ventas), variacion_anual(total()$Ventas, total_previo()$Ventas))
  })
  # Monto en USD y, entre paréntesis, el % sobre ventas
  # Margen en USD, su % sobre ventas y la variación del monto en USD vs. año anterior
  output$kpi_margen_bruto <- renderUI({
    t <- total()
    tagList(paste0(fmt_usd(t$Margen_Bruto_USD), " (", fmt_pct(t$Margen_Bruto_Porc), ")"),
            variacion_anual(t$Margen_Bruto_USD, total_previo()$Margen_Bruto_USD))
  })
  output$kpi_margen_neto <- renderUI({
    t <- total()
    tagList(paste0(fmt_usd(t$Margen_Neto_USD), " (", fmt_pct(t$Margen_Neto_USD / t$Ventas), ")"),
            variacion_anual(t$Margen_Neto_USD, total_previo()$Margen_Neto_USD))
  })
  output$kpi_clientes <- renderUI({
    tagList(fmt_n(total()$Clientes), variacion_anual(total()$Clientes, total_previo()$Clientes))
  })
  
  # Barras agrupadas Ventas vs un margen (bruto o neto), por Tier
  barras_ventas_margen <- function(campo_margen, nombre_margen) {
    d <- por_tier()
    plot_ly(d, x = ~Tier) |>
      add_trace(y = ~Ventas, type = "bar", name = "Ventas", marker = list(color = "#1C2D42"),
                text = fmt_usd1(d$Ventas), textposition = "none", hoverinfo = "name+text") |>
      add_trace(y = d[[campo_margen]], type = "bar", name = nombre_margen, marker = list(color = "#9E9E9E"),
                text = fmt_usd1(d[[campo_margen]]), textposition = "none", hoverinfo = "name+text") |>
      layout(barmode = "group", xaxis = list(title = "Tier"),
             yaxis = c(list(title = "USD"), eje_hasta_max(c(d$Ventas, d[[campo_margen]]), fmt_usd)),
             legend = list(orientation = "h", x = 0, y = 1.2)) |>
      config(displayModeBar = FALSE)
  }
  output$plot_ventas_mbruto <- renderPlotly({ barras_ventas_margen("Margen_Bruto_USD", "Margen bruto") })
  output$plot_ventas_mneto  <- renderPlotly({ barras_ventas_margen("Margen_Neto_USD", "Margen neto") })
  
  output$plot_clientes <- renderPlotly({
    d <- por_tier()
    plot_ly(d, x = ~Tier, y = ~Clientes, type = "bar",
            marker = list(color = paleta_tier[d$Tier]),
            text = fmt_n(d$Clientes), textposition = "none", hoverinfo = "x+text") |>
      layout(xaxis = list(title = "Tier"),
             yaxis = c(list(title = "Clientes"), eje_hasta_max(d$Clientes, fmt_n))) |>
      config(displayModeBar = FALSE)
  })
  
  hacer_pie <- function(campo) {
    d <- por_tier()
    plot_ly(d, labels = ~paste("Tier", Tier), values = d[[campo]], type = "pie",
            hole = 0.5, marker = list(colors = paleta_tier[d$Tier]),
            textinfo = "label+percent", textposition = "inside",
            insidetextorientation = "horizontal",
            textfont = list(size = TAM_TEXTO_PIE, color = "white"),
            hoverinfo = "label+percent") |>
      layout(showlegend = FALSE, margin = list(t = 4, b = 4, l = 4, r = 4)) |>
      config(displayModeBar = FALSE)
  }
  output$pie_clientes     <- renderPlotly({ hacer_pie("Clientes") })
  output$pie_ventas       <- renderPlotly({ hacer_pie("Ventas") })
  output$pie_margen_bruto <- renderPlotly({ hacer_pie("Margen_Bruto_USD") })
  output$pie_margen_neto  <- renderPlotly({ hacer_pie("Margen_Neto_USD") })
  
  # ================= Vista 2 =================
  datos2 <- reactive({
    req(input$anio2)
    datos |>
      filter(Annual == input$anio2) |>
      mutate(Etiqueta = factor(if_else(Tier == "Tot", "Total", paste("Tier", Tier)),
                               levels = c("Tier 1", "Tier 2", "Tier 3", "Tier 4", "Total")))
  })
  
  total2 <- reactive({ datos2() |> filter(Tier == "Tot") })
  
  # Fila "Tot" del año anterior, para las variaciones (vacía si no existe)
  total2_previo <- reactive({
    datos |> filter(Annual == as.numeric(input$anio2) - 1, Tier == "Tot")
  })
  
  # ---- encabezados (fila "Tot" del año + variación vs. año anterior), en ambas partes ----
  kpi_defs <- list(
    clientes   = function(t, p) tagList(fmt_n(t$Clientes), variacion_anual(t$Clientes, p$Clientes)),
    compra     = function(t, p) tagList(fmt_usd0(t$Compra_anual), variacion_anual(t$Compra_anual, p$Compra_anual)),
    mb_cli     = function(t, p) tagList(paste0(fmt_usd0(t$Marg_Cli_USD), " (", fmt_pct(t$Marg_Cli_Porc), ")"),
                                        variacion_anual(t$Marg_Cli_USD, p$Marg_Cli_USD)),
    mn_cli     = function(t, p) tagList(paste0(fmt_usd0(t$Rent_Neto_Cli_USD), " (", fmt_pct(t$Rent_Neto_Cli_Porc), ")"),
                                        variacion_anual(t$Rent_Neto_Cli_USD, p$Rent_Neto_Cli_USD)),
    ticket     = function(t, p) tagList(fmt_usd0(t$Ticket_Prom), variacion_anual(t$Ticket_Prom, p$Ticket_Prom)),
    pedidos    = function(t, p) tagList(fmt_dec1(t$Frecuencia), variacion_anual(t$Frecuencia, p$Frecuencia)),
    categorias = function(t, p) tagList(fmt_dec1(t$Mix_Cat_Cli), variacion_anual(t$Mix_Cat_Cli, p$Mix_Cat_Cli))
  )
  for (nm in names(kpi_defs)) {
    for (suf in c("", "_b", "_c")) {
      local({
        n <- nm; s <- suf
        output[[paste0("v2_", n, s)]] <- renderUI({ kpi_defs[[n]](total2(), total2_previo()) })
      })
    }
  }
  
  # ---- comparativos por Tier (Tier 1-4 + Total como referencia en gris) ----
  colores_cmp <- unname(c(paleta_tier[c("1", "2", "3", "4")], "#8A8F9A"))
  
  # variacion: NULL (sin variación), "rel" (variación %) o "pp" (puntos porcentuales)
  barras_tier <- function(campo, formato, pct = FALSE, variacion = NULL) {
    d <- datos2() |> arrange(Etiqueta)
    y <- d[[campo]]
    etiqueta <- formato(y)
    if (!is.null(variacion)) {
      previo <- datos |> filter(Annual == as.numeric(input$anio2) - 1)
      y_previo <- previo[[campo]][match(d$Tier, previo$Tier)]
      etiqueta <- paste0(etiqueta, var_html(y, y_previo, variacion))
    }
    # más espacio arriba cuando la etiqueta tiene dos líneas
    tope <- if (is.null(variacion)) 1.25 else 1.45
    p <- plot_ly(d, x = ~Etiqueta, y = y, type = "bar",
                 marker = list(color = colores_cmp),
                 text = etiqueta, textposition = "outside",
                 hoverinfo = "x+text") |>
      layout(margin = list(t = 8, b = 24, l = 36, r = 8), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "", range = c(0, max(y) * tope),
                          tickformat = if (pct) ".0%" else NULL))%>%
      config(
        displayModeBar = FALSE
      )
    p
  }
  
  # ---- Parte 1 ----
  output$cmp_clientes   <- renderPlotly({ barras_tier("Clientes", fmt_n, variacion = "rel") })
  output$cmp_compra     <- renderPlotly({ barras_tier("Compra_anual", fmt_usd1, variacion = "rel") })
  output$cmp_mb_cli_usd <- renderPlotly({ barras_tier("Marg_Cli_USD", fmt_usd1, variacion = "rel") })
  output$cmp_mn_cli_usd <- renderPlotly({ barras_tier("Rent_Neto_Cli_USD", fmt_usd1, variacion = "rel") })
  output$cmp_mb_cli_pct <- renderPlotly({ barras_tier("Marg_Cli_Porc", fmt_pct, pct = TRUE, variacion = "pp") })
  output$cmp_mn_cli_pct <- renderPlotly({ barras_tier("Rent_Neto_Cli_Porc", fmt_pct, pct = TRUE, variacion = "pp") })
  output$cmp_ticket     <- renderPlotly({ barras_tier("Ticket_Prom", fmt_usd1, variacion = "rel") })
  
  # ---- Parte 2 ----
  output$cmp_pedidos    <- renderPlotly({ barras_tier("Frecuencia", fmt_dec1, variacion = "rel") })
  output$cmp_categorias <- renderPlotly({ barras_tier("Mix_Cat_Cli", fmt_dec1, variacion = "rel") })
  output$cmp_cross      <- renderPlotly({ barras_tier("Cross_Sell_Rate", fmt_pct, pct = TRUE, variacion = "pp") })
  
  # Leyenda a la derecha del gráfico (Mix y Penetración de categorías)
  leyenda_derecha <- list(orientation = "v", x = 1.02, xanchor = "left", y = 0.5, yanchor = "middle",
                          font = list(size = 9))
  margen_cmp      <- list(t = 8, b = 24, l = 36, r = 8)
  
  # Mix de categorías: barra apilada al 100% por Tier (% de las ventas de cada categoría)
  output$cmp_mix_cat <- renderPlotly({
    d <- datos2() |> filter(Tier != "Tot") |> arrange(Etiqueta) |> mutate(Etiqueta = droplevels(Etiqueta))
    campos <- c(A = "Mix_Ventas_A", B = "Mix_Ventas_B", C = "Mix_Ventas_C")
    p <- plot_ly(d, x = ~Etiqueta)
    for (cat in names(campos)) {
      y <- d[[campos[[cat]]]]
      p <- p |> add_trace(y = y, type = "bar", name = paste("Categoría", cat), marker = list(color = paleta_cat[[cat]]),
                          text = fmt_pct(y), textposition = "inside", insidetextanchor = "middle",
                          textfont = list(size = 8, color = "white"), hoverinfo = "x+name+text")
    }
    p |>
      layout(barmode = "stack", margin = margen_cmp, font = list(size = 10), legend = leyenda_derecha,
             xaxis = list(title = ""), yaxis = list(title = "", tickformat = ".0%", range = c(0, 1))) |>
      config(displayModeBar = FALSE)
  })
  
  # Penetración: % de clientes que compra cada categoría, por Tier y Total
  # Sobre cada barra va solo la variación vs. año anterior (pp); el valor se ve al pasar el mouse
  output$cmp_penet <- renderPlotly({
    d <- datos2() |> arrange(Etiqueta)
    previo <- datos |> filter(Annual == as.numeric(input$anio2) - 1)
    campos <- c(A = "Penet_A", B = "Penet_B", C = "Penet_C")
    p <- plot_ly(d, x = ~Etiqueta)
    for (cat in names(campos)) {
      y <- d[[campos[[cat]]]]
      y_previo <- previo[[campos[[cat]]]][match(d$Tier, previo$Tier)]
      p <- p |> add_trace(y = y, type = "bar", name = paste("Categoría", cat), marker = list(color = paleta_cat[[cat]]),
                          text = var_html(y, y_previo, "pp", salto = FALSE, tam = TAM_VAR_GRAFICO + 2), textposition = "outside",
                          hovertext = paste0("Categoría ", cat, ": ", fmt_pct(y), var_html(y, y_previo, "pp")),
                          hoverinfo = "x+text")
    }
    p |>
      layout(barmode = "group", margin = margen_cmp, font = list(size = 10), legend = leyenda_derecha,
             xaxis = list(title = ""), yaxis = list(title = "", tickformat = ".0%", range = c(0, 1.12))) |>
      config(displayModeBar = FALSE)
  })
  
  # Rentabilidad neta por categoría y cliente: margen neto USD de cada categoría
  # dividido por los clientes que compran esa categoría, por Tier y Total
  output$cmp_rent_cat_cli <- renderPlotly({
    d <- categorias |>
      filter(Annual == input$anio2) |>
      mutate(Rent_Cli = Margen_Neto_USD / Clientes_Compradores,
             Etiqueta = factor(if_else(Tier == "Tot", "Total", paste("Tier", Tier)),
                               levels = c("Tier 1", "Tier 2", "Tier 3", "Tier 4", "Total"))) |>
      arrange(Etiqueta, Cat_Corta)
    validate(need(nrow(d) > 0, "Sin datos de categorías para este año."))
    previo <- categorias |>
      filter(Annual == as.numeric(input$anio2) - 1) |>
      mutate(Rent_Cli = Margen_Neto_USD / Clientes_Compradores)
    p <- plot_ly()
    for (cat in levels(d$Cat_Corta)) {
      dc <- d |> filter(Cat_Corta == cat)
      pc <- previo |> filter(Cat_Corta == cat)
      rent_previa <- pc$Rent_Cli[match(dc$Tier, pc$Tier)]
      p <- p |> add_trace(data = dc, x = ~Etiqueta, y = ~Rent_Cli, type = "bar", name = paste("Categoría", cat),
                          marker = list(color = paleta_cat[[cat]]),
                          text = paste0(fmt_usd1(dc$Rent_Cli), var_html(dc$Rent_Cli, rent_previa, "rel")),
                          textposition = "outside",
                          textfont = list(size = 8),
                          hovertext = paste0("Categoría ", cat, ": ", fmt_usd1(dc$Rent_Cli), " por cliente (",
                                             fmt_n(dc$Clientes_Compradores), " clientes, margen neto ",
                                             fmt_pct(dc$Margen_Neto), ")"),
                          hoverinfo = "x+text")
    }
    p |>
      layout(barmode = "group", margin = margen_cmp, font = list(size = 10), legend = leyenda_derecha,
             xaxis = list(title = ""),
             yaxis = list(title = "", range = c(0, max(d$Rent_Cli, na.rm = TRUE) * 1.45))) |>
      config(displayModeBar = FALSE)
  })

  # ================= Vista 3 =================
  datos3 <- reactive({
    req(input$anio3)
    datos |>
      filter(Annual == input$anio3) |>
      mutate(Etiqueta = factor(if_else(Tier == "Tot", "Total", paste("Tier", Tier)),
                               levels = c("Tier 1", "Tier 2", "Tier 3", "Tier 4", "Total")))
  })
  
  output$cmp_nps <- renderPlotly({
    d <- datos3() |> arrange(Etiqueta)
    validate(need(nrow(d) > 0, "Sin datos para este año."))
    y <- d$NPS
    plot_ly(d, x = ~Etiqueta, y = y, type = "bar",
            marker = list(color = colores_cmp),
            text = fmt_dec1(y), textposition = "outside", hoverinfo = "x+text") |>
      layout(margin = list(t = 8, b = 24, l = 36, r = 8), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "", range = c(0, max(y, na.rm = TRUE) * 1.2)))%>%
      config(
        displayModeBar = FALSE
      )
  })
  
  output$cmp_recompra <- renderPlotly({
    d <- datos3() |> arrange(Etiqueta)
    validate(need(nrow(d) > 0, "Sin datos para este año."))
    y <- d$Recompra
    plot_ly(d, x = ~Etiqueta, y = y, type = "bar",
            marker = list(color = colores_cmp),
            text = fmt_pct(y), textposition = "outside", hoverinfo = "x+text") |>
      layout(margin = list(t = 8, b = 24, l = 36, r = 8), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "", tickformat = ".0%", range = c(0, max(y, na.rm = TRUE) * 1.3)))%>%
      config(
        displayModeBar = FALSE
      )
  })
  
  # Clientes perdidos: número (barra) y % sobre los clientes que tenía el Tier el año anterior
  output$cmp_perdidos <- renderPlotly({
    d <- datos3() |> arrange(Etiqueta)
    validate(need(!all(is.na(d$Clientes_Perdidos)), "Sin datos de clientes perdidos para este año."))
    previo <- datos |> filter(Annual == as.numeric(input$anio3) - 1)
    pct <- d$Clientes_Perdidos / previo$Clientes[match(d$Tier, previo$Tier)]
    etiqueta <- paste0(fmt_n(d$Clientes_Perdidos),
                       "<br><span style='font-size:", TAM_VAR_GRAFICO + 1, "px;color:#5A5F66'>(",
                       fmt_pct(pct), ")</span>")
    plot_ly(d, x = ~Etiqueta, y = ~Clientes_Perdidos, type = "bar",
            marker = list(color = colores_cmp),
            text = etiqueta, textposition = "outside", hoverinfo = "x+text") |>
      layout(margin = list(t = 8, b = 24, l = 36, r = 8), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "", range = c(0, max(d$Clientes_Perdidos, na.rm = TRUE) * 1.45))) |>
      config(displayModeBar = FALSE)
  })
  
  # Facturación perdida: ventas del año anterior de los clientes perdidos
  output$cmp_fact_perdida <- renderPlotly({
    d <- datos3() |> arrange(Etiqueta)
    validate(need(!all(is.na(d$Fact_Perdida_USD)), "Sin datos de facturación perdida para este año."))
    plot_ly(d, x = ~Etiqueta, y = ~Fact_Perdida_USD, type = "bar",
            marker = list(color = colores_cmp),
            text = fmt_usd1(d$Fact_Perdida_USD), textposition = "outside",
            hovertext = paste0(fmt_usd1(d$Fact_Perdida_USD), " (", fmt_pct(d$Fact_Perdida_Porc),
                               " de las ventas del año anterior)"),
            hoverinfo = "x+text") |>
      layout(margin = list(t = 8, b = 24, l = 36, r = 8), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "", range = c(0, max(d$Fact_Perdida_USD, na.rm = TRUE) * 1.25))) |>
      config(displayModeBar = FALSE)
  })
  
  # Cuali_NPS trae palabras/temas separados por coma (a veces por un apóstrofe
  # suelto cuando dos celdas quedaron pegadas); se cuenta cuántas veces
  # aparece cada palabra entre los Tiers 1 a 4 del año seleccionado.
  output$nube_nps <- renderPlot({
    req(input$tier_nube)
    tiers_nube <- if (input$tier_nube == "Todos") c("1", "2", "3", "4") else input$tier_nube
    texto <- datos3() |> filter(Tier %in% tiers_nube) |> pull(Cuali_NPS)
    palabras <- texto |>
      strsplit("[,']") |>
      unlist() |>
      trimws()
    palabras <- palabras[palabras != "" & !is.na(palabras)]
    frecuencia <- as.data.frame(table(palabras), stringsAsFactors = FALSE) |>
      rename(word = palabras, freq = Freq) |>
      arrange(desc(freq))
    validate(need(nrow(frecuencia) > 0, "No hay comentarios para este año."))
    # Semáforo de incidencia: naranja = menos menciones, rojo = más menciones
    paleta_nube <- colorRampPalette(c(COLOR_NUBE_BAJA, COLOR_NUBE_ALTA))(100)
    rango <- max(frecuencia$freq) - min(frecuencia$freq)
    nivel <- if (rango == 0) rep(100, nrow(frecuencia)) else
      1 + round(99 * (frecuencia$freq - min(frecuencia$freq)) / rango)
    par(mar = c(0, 0, 0, 0))
    wordcloud::wordcloud(
      words = frecuencia$word, freq = frecuencia$freq,
      scale = c(1.8, 0.6), min.freq = 1, random.order = FALSE, rot.per = 0,
      colors = paleta_nube[nivel], ordered.colors = TRUE
    )
  })
  
  # ================= Vista 4 =================
  datos4 <- reactive({
    req(input$anio4)
    datos |>
      filter(Annual == input$anio4) |>
      mutate(Etiqueta = factor(if_else(Tier == "Tot", "Total", paste("Tier", Tier)),
                               levels = c("Tier 1", "Tier 2", "Tier 3", "Tier 4", "Total")))
  })
  
  barra_pct_tier <- function(campo) {
    d <- datos4() |> arrange(Etiqueta)
    validate(need(nrow(d) > 0, "Sin datos para este año."))
    y <- d[[campo]]
    validate(need(!all(is.na(y)), "Este año no tiene datos de contactabilidad."))
    plot_ly(d, x = ~Etiqueta, y = y, type = "bar",
            marker = list(color = colores_cmp),
            text = fmt_pct(y), textposition = "outside", hoverinfo = "x+text") |>
      layout(margin = list(t = 8, b = 24, l = 36, r = 8), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "", tickformat = ".0%", range = c(0, max(y, na.rm = TRUE) * 1.3)))%>%
      config(
        displayModeBar = FALSE
      )
  }
  
  output$cmp_contactable <- renderPlotly({ barra_pct_tier("Contactable") })
  output$cmp_mail        <- renderPlotly({ barra_pct_tier("Mail") })
  output$cmp_wsp         <- renderPlotly({ barra_pct_tier("WSP") })
  
  # ================= Vista 5 =================
  # Serie de tiempo con el Total de la empresa (fila "Tot") en cada año,
  # sin filtro de año ni comparación por Tier.
  datos_captacion <- reactive({
    datos |> filter(Tier == "Tot", Annual %in% anios) |> arrange(Annual) |> mutate(Annual = factor(Annual))
  })
  
  output$cap_clientes <- renderPlotly({
    d <- datos_captacion()
    plot_ly(d, x = ~Annual) |>
      add_trace(y = ~Clientes_Nuevos, type = "bar", name = "Clientes nuevos",
                yaxis = "y1", marker = list(color = "#2B5F5A"),
                text = fmt_n(d$Clientes_Nuevos), textposition = "none", hoverinfo = "name+text") |>
      add_trace(y = ~Clientes_Nuevos_Porc, type = "scatter", mode = "lines+markers",
                name = "% del total", yaxis = "y2",
                line = list(color = "#C98A3B", dash = "dot"), marker = list(color = "#C98A3B"),
                text = fmt_pct(d$Clientes_Nuevos_Porc), hoverinfo = "name+text") |>
      layout(margin = list(t = 8, b = 24, l = 48, r = 48), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "Clientes"),
             yaxis2 = list(title = "% del total", overlaying = "y", side = "right", tickformat = ".0%"),
             legend = list(orientation = "h", x = 0, y = 1.15))%>%
      config(
        displayModeBar = FALSE
      )
  })
  
  output$cap_ventas <- renderPlotly({
    d <- datos_captacion()
    plot_ly(d, x = ~Annual) |>
      add_trace(y = ~Ventas_USD_Nuevos, type = "bar", name = "Ventas (USD)",
                yaxis = "y1", marker = list(color = "#1C2D42"),
                text = fmt_usd1(d$Ventas_USD_Nuevos), textposition = "none", hoverinfo = "name+text") |>
      add_trace(y = ~Ventas_Porc_Nuevos, type = "scatter", mode = "lines+markers",
                name = "% del total", yaxis = "y2",
                line = list(color = "#C98A3B", dash = "dot"), marker = list(color = "#C98A3B"),
                text = fmt_pct(d$Ventas_Porc_Nuevos), hoverinfo = "name+text") |>
      layout(margin = list(t = 8, b = 24, l = 56, r = 48), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "USD"),
             yaxis2 = list(title = "% del total", overlaying = "y", side = "right", tickformat = ".0%"),
             legend = list(orientation = "h", x = 0, y = 1.15))%>%
      config(
        displayModeBar = FALSE
      )
  })
  
  output$cap_recompra <- renderPlotly({
    d <- datos_captacion()
    y <- d$Recompra_Nuevos
    plot_ly(d, x = ~Annual, y = y, type = "bar",
            marker = list(color = "#5B8C87"),
            text = fmt_pct(y), textposition = "outside", hoverinfo = "x+text") |>
      layout(margin = list(t = 8, b = 24, l = 36, r = 8), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "", tickformat = ".0%", range = c(0, max(y, na.rm = TRUE) * 1.3)))%>%
      config(
        displayModeBar = FALSE
      )
  })


  # ================= Valor de Clientes =================
  vc_datos <- reactive({
    req(input$anio_vc)
    valoracion |> filter(Annual == input$anio_vc)
  })
  vc_total <- reactive({ vc_datos() |> filter(Tier == "Tot") })
  # Año anterior solo si está entre los años del filtro (2021 no tiene clientes
  # nuevos en los datos y su Customer Equity no es comparable)
  vc_previo <- reactive({
    a <- as.numeric(input$anio_vc) - 1
    valoracion |> filter(Annual == a, Tier == "Tot", a %in% anios)
  })

  output$vc_ce <- renderUI({
    t <- vc_total(); p <- vc_previo()
    tagList(fmt_usd(t$Customer_Equity_USD), variacion_anual(t$Customer_Equity_USD, p$Customer_Equity_USD))
  })
  output$vc_ce_cli <- renderUI({
    t <- vc_total(); p <- vc_previo()
    tagList(fmt_usd2(t$CE_por_Cliente_USD), variacion_anual(t$CE_por_Cliente_USD, p$CE_por_Cliente_USD))
  })
  output$vc_cac <- renderUI({
    t <- vc_total(); p <- vc_previo()
    tagList(fmt_usd(t$Inversion_Captacion_USD),
            variacion_anual(t$Inversion_Captacion_USD, p$Inversion_Captacion_USD, invertir = TRUE))
  })
  output$vc_cac_cli <- renderUI({
    t <- vc_total(); p <- vc_previo()
    tagList(fmt_usd2(t$CAC_USD), variacion_anual(t$CAC_USD, p$CAC_USD, invertir = TRUE))
  })

  # Rango del eje Y con espacio para etiquetas, también cuando hay valores negativos
  rango_y <- function(y, arriba = 1.35) {
    lo <- min(0, min(y, na.rm = TRUE)); hi <- max(0, max(y, na.rm = TRUE))
    c(if (lo < 0) lo - 0.35 * max(abs(c(lo, hi))) else 0, hi * arriba)
  }

  # Barras por Tier con monto USD y % del total
  barras_usd_pct <- function(d, y, pct, hover) {
    plot_ly(d, x = ~paste("Tier", Tier), y = y, type = "bar",
            marker = list(color = paleta_tier[d$Tier]),
            text = paste0(fmt_usd1(y), "<br>(", fmt_pct(pct), ")"), textposition = "outside",
            hovertext = hover, hoverinfo = "x+text") |>
      layout(margin = list(t = 8, b = 24, l = 48, r = 8), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "", range = rango_y(y), tickformat = "$.2s", zeroline = TRUE)) |>
      config(displayModeBar = FALSE)
  }

  output$vc_graf_ce <- renderPlotly({
    d <- vc_datos() |> filter(Tier != "Tot") |> arrange(Tier)
    validate(need(nrow(d) > 0, "Sin datos para este año."))
    hover <- paste0("Clientes actuales: ", fmt_usd1(d$CE_Actuales_USD),
                    "<br>Clientes futuros: ", fmt_usd1(d$CE_Futuros_USD),
                    "<br>Por cliente: ", fmt_usd2(d$CE_por_Cliente_USD),
                    "<br>CLV cliente existente: ", fmt_usd2(d$CLV_Existente_USD))
    barras_usd_pct(d, d$Customer_Equity_USD, d$CE_Part_Nivel, hover)
  })

  output$vc_graf_cac <- renderPlotly({
    d <- vc_datos() |> filter(Tier != "Tot") |> arrange(Tier)
    validate(need(!all(is.na(d$Inversion_Captacion_USD)), "Sin datos de captación para este año."))
    y <- d$Inversion_Captacion_USD
    hover <- paste0(fmt_n(d$Clientes_Nuevos), " clientes nuevos × ", fmt_usd2(d$CAC_USD),
                    "<br>CLV cliente nuevo: ", fmt_usd2(d$CLV_Nuevo_USD),
                    "<br>CLV / CAC: ", fmt_dec1(d$CLV_CAC), "x")
    barras_usd_pct(d, y, y / sum(y, na.rm = TRUE), hover)
  })

  # ================= Simulación de Valor =================
  # Recompra y churn son complementarios: al mover uno se actualiza el otro
  for (g in GRUPOS_SIM) {
    local({
      s <- g
      id_rec <- paste0("sim_rec_", s); id_churn <- paste0("sim_churn_", s)
      observeEvent(input[[id_rec]], {
        if (!isTRUE(all.equal(input[[id_churn]], -input[[id_rec]])))
          updateSliderInput(session, id_churn, value = -input[[id_rec]])
      }, ignoreInit = TRUE)
      observeEvent(input[[id_churn]], {
        if (!isTRUE(all.equal(input[[id_rec]], -input[[id_churn]])))
          updateSliderInput(session, id_rec, value = -input[[id_churn]])
      }, ignoreInit = TRUE)
    })
  }

  observeEvent(input$sim_reset, {
    for (g in GRUPOS_SIM) for (p in PARAMS_SIM) updateSliderInput(session, paste0("sim_", p, "_", g), value = 0)
  })

  valor_sim <- function(p, s) {
    v <- input[[paste0("sim_", p, "_", s)]]
    if (is.null(v)) 0 else v
  }

  # Resultado por Tier con los parámetros elegidos (cambio Total + cambio del Tier)
  sim <- reactive({
    filas <- lapply(TIERS, function(t) {
      b  <- base_sim |> filter(Tier == t)
      dr <- (valor_sim("rec", "tot") + valor_sim("rec", t)) / 100
      dc <- (valor_sim("cac", "tot") + valor_sim("cac", t)) / 100
      dt <- (valor_sim("ticket", "tot") + valor_sim("ticket", t)) / 100
      df <- (valor_sim("frec", "tot") + valor_sim("frec", t)) / 100
      r  <- simular_tier(b, dr, dc, (1 + dt) * (1 + df))
      r$f <- (1 + dt) * (1 + df)
      r$Ticket_Sim <- b$Ticket_Prom * (1 + dt)
      r$Frec_Sim   <- b$Frecuencia * (1 + df)
      as.data.frame(r)
    })
    bind_rows(filas)
  })

  # Mismo modelo sin cambios = escenario neutro
  sim_neutro <- bind_rows(lapply(TIERS, function(t) as.data.frame(simular_tier(base_sim |> filter(Tier == t)))))

  output$sim_kpi_hoy <- renderUI({
    ce <- sum(base_sim$Customer_Equity_USD)
    tagList(fmt_usd(ce), tags$span(paste0(" (", fmt_usd2(ce / base_tot$Clientes), " por cliente)"),
                                   style = "font-size: 0.7rem; font-weight: 400;"))
  })
  output$sim_kpi_ce <- renderUI({
    s <- sim()
    tagList(fmt_usd(sum(s$CE)), variacion_anual(sum(s$CE), sum(s$CE_Hoy)))
  })
  output$sim_kpi_dif <- renderUI({
    s <- sim(); dif <- sum(s$CE) - sum(sim_neutro$CE)
    tagList(paste0(if (dif > 0) "+" else "", fmt_usd(dif)), variacion_anual(sum(s$CE), sum(sim_neutro$CE)))
  })
  output$sim_kpi_ventas <- renderUI({
    s <- sim()
    tagList(fmt_usd(sum(s$Ventas_Proy)), variacion_anual(sum(s$Ventas_Proy), base_tot$Ventas))
  })
  output$sim_kpi_clientes <- renderUI({
    s <- sim()
    tagList(fmt_n(sum(s$Clientes_Proy)), variacion_anual(sum(s$Clientes_Proy), base_tot$Clientes))
  })

  # Hoy, escenarios del archivo (pesimista, neutro, optimista) y el simulado
  output$sim_graf_escenarios <- renderPlotly({
    s <- sim()
    e <- escenarios |> filter(Annual == ANIO_SIM, Tier == "Tot")
    e <- e[match(c("Pesimista", "Neutro", "Optimista"), e$Escenario), ]
    nombres <- c(paste("Hoy", ANIO_SIM), "Pesimista", "Neutro", "Optimista", "Simulado")
    x   <- factor(nombres, levels = nombres)
    act <- c(e$CE_Actuales_Hoy_USD[1], e$CE_Actuales_Proy_USD, sum(s$CE_Act))
    fut <- c(e$CE_Futuros_Hoy_USD[1], e$CE_Futuros_Proy_USD, sum(s$CE_Fut))
    tot <- act + fut
    plot_ly(x = x) |>
      add_trace(y = act, type = "bar", name = "Clientes actuales",
                marker = list(color = c(rep(COLOR_ACTUALES, 4), COLOR_SIMULADO)),
                text = fmt_usd1(act), textposition = "none", hoverinfo = "x+name+text") |>
      add_trace(y = fut, type = "bar", name = "Clientes futuros",
                marker = list(color = c(rep(COLOR_FUTUROS, 4), COLOR_SIM_FUT)),
                text = fmt_usd1(fut), textposition = "none", hoverinfo = "x+name+text") |>
      add_annotations(x = x, y = pmax(tot, act), yanchor = "bottom", showarrow = FALSE,
                      text = paste0("<b>", fmt_usd1(tot), "</b>", var_html(tot, c(NA, rep(tot[1], 4)))),
                      font = list(size = 9)) |>
      layout(barmode = "relative", margin = list(t = 8, b = 24, l = 48, r = 8), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "", tickformat = "$.2s", range = c(0, max(tot, act) * 1.35)),
             legend = list(orientation = "h", x = 0, y = 1.12, font = list(size = 9))) |>
      config(displayModeBar = FALSE)
  })

  output$sim_graf_tier <- renderPlotly({
    s <- sim()
    x <- paste("Tier", s$Tier)
    previo <- ifelse(s$CE_Hoy > 0, s$CE_Hoy, NA)   # sin variación % si el valor de hoy es negativo
    plot_ly(x = x) |>
      add_trace(y = s$CE_Hoy, type = "bar", name = paste("Hoy", ANIO_SIM), marker = list(color = COLOR_FUTUROS),
                text = fmt_usd1(s$CE_Hoy), textposition = "outside", textfont = list(size = 8),
                hoverinfo = "x+name+text") |>
      add_trace(y = s$CE, type = "bar", name = paste("Simulado", ANIO_PROY), marker = list(color = COLOR_SIMULADO),
                text = paste0(fmt_usd1(s$CE), var_html(s$CE, previo)), textposition = "outside",
                textfont = list(size = 8), hoverinfo = "x+name+text") |>
      layout(barmode = "group", margin = list(t = 8, b = 24, l = 48, r = 8), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "", tickformat = "$.2s", range = rango_y(c(s$CE_Hoy, s$CE), 1.45)),
             legend = list(orientation = "h", x = 0, y = 1.12, font = list(size = 9))) |>
      config(displayModeBar = FALSE)
  })

  output$sim_graf_puente <- renderPlotly({
    s <- sim()
    etiquetas <- c("CE hoy", "Churn", "Maduración nuevos", "Captación nuevos",
                   "Cambio parámetros", "Cambio CE futuros", paste("CE", ANIO_PROY))
    vals <- c(sum(s$CE_Hoy), sum(s$P_Churn), sum(s$P_Madur), sum(s$P_Capt),
              sum(s$P_Param), sum(s$P_Fut), sum(s$CE))
    tope <- max(cumsum(vals[1:6]), vals[7])
    plot_ly(type = "waterfall", x = factor(etiquetas, levels = etiquetas), y = vals,
            measure = c("absolute", rep("relative", 5), "total"),
            text = fmt_usd1(vals), textposition = "outside", textfont = list(size = 8),
            hoverinfo = "x+text",
            increasing = list(marker = list(color = COLOR_VERDE)),
            decreasing = list(marker = list(color = COLOR_ROJO)),
            totals = list(marker = list(color = COLOR_ACTUALES)),
            connector = list(line = list(color = "#BDBDBD", width = 1))) |>
      layout(margin = list(t = 8, b = 24, l = 48, r = 8), font = list(size = 9), showlegend = FALSE,
             xaxis = list(title = "", tickfont = list(size = 8)),
             yaxis = list(title = "", tickformat = "$.2s", range = c(0, tope * 1.2))) |>
      config(displayModeBar = FALSE)
  })

  # Ingresos por cohorte: años reales + año proyectado con los parámetros simulados
  output$sim_graf_cohortes <- renderPlotly({
    s <- sim()
    real <- cohortes |> filter(Tipo == "Real", Tier == "Tot") |> select(Annual, customer_cohort, Ventas)
    proy <- bind_rows(lapply(TIERS, function(t) {
      r  <- s |> filter(Tier == t)
      b  <- base_sim |> filter(Tier == t)
      cc <- cohortes |> filter(Tipo == "Real", Annual == ANIO_SIM, Tier == t)
      nuevo <- cc$customer_cohort == as.character(ANIO_SIM)
      cl    <- cc$Clientes * ifelse(nuevo, r$rn, r$re)
      anio_c <- suppressWarnings(as.numeric(cc$customer_cohort))
      edad  <- ifelse(is.na(anio_c), 99, ANIO_PROY - anio_c)
      peso  <- cl * factor_edad(edad)
      v_ret <- r$Retenidos * b$Compra_Cli_Existente * r$f
      data.frame(customer_cohort = c(cc$customer_cohort, as.character(ANIO_PROY)),
                 Ventas = c(v_ret * peso / sum(peso), r$Nuevos * b$Compra_Cli_Nuevo * r$f),
                 stringsAsFactors = FALSE)
    })) |>
      group_by(customer_cohort) |> summarise(Ventas = sum(Ventas), .groups = "drop") |>
      mutate(Annual = ANIO_PROY)
    d <- bind_rows(real, proy) |>
      mutate(Anio_Et = if_else(Annual == ANIO_PROY, paste0(Annual, " (sim.)"), as.character(Annual)))
    niveles_x <- unique(d$Anio_Et[order(d$Annual)])
    d <- d |> mutate(Anio_Et = factor(Anio_Et, levels = niveles_x))
    totales <- d |> group_by(Anio_Et) |> summarise(Ventas = sum(Ventas), .groups = "drop")
    p <- plot_ly()
    for (co in names(paleta_cohorte)) {
      dc <- d |> filter(customer_cohort == co)
      if (nrow(dc) == 0) next
      p <- p |> add_trace(data = dc, x = ~Anio_Et, y = ~Ventas, type = "bar", name = co,
                          marker = list(color = paleta_cohorte[[co]]),
                          text = fmt_usd1(dc$Ventas), textposition = "none", hoverinfo = "x+name+text")
    }
    p |>
      add_annotations(x = totales$Anio_Et, y = totales$Ventas, yanchor = "bottom", showarrow = FALSE,
                      text = paste0("<b>", fmt_usd1(totales$Ventas), "</b>"), font = list(size = 9)) |>
      layout(barmode = "stack", margin = list(t = 8, b = 24, l = 48, r = 8), font = list(size = 10),
             xaxis = list(title = ""),
             yaxis = list(title = "", tickformat = "$.2s", range = c(0, max(totales$Ventas) * 1.2)),
             legend = list(orientation = "v", x = 1.02, xanchor = "left", y = 0.5, yanchor = "middle",
                           font = list(size = 9), title = list(text = "Cohorte"))) |>
      config(displayModeBar = FALSE)
  })

  # Tabla: valor base del año y valor simulado de cada parámetro (en negrita si cambió)
  output$sim_tabla <- renderTable({
    s <- sim()
    celda <- function(a, b, fmt) {
      txt <- paste0(fmt(a), " → ", fmt(b))
      ifelse(abs(a - b) > 1e-6 * pmax(1, abs(a)), paste0("<b>", txt, "</b>"), txt)
    }
    rec_base <- datos$Recompra[match(paste(ANIO_SIM, s$Tier), paste(datos$Annual, datos$Tier))]
    tiers <- data.frame(check.names = FALSE,
      Tier = paste("Tier", s$Tier),
      Recompra = celda(rec_base, s$Recompra, fmt_pct),
      Churn = celda(1 - rec_base, 1 - s$Recompra, fmt_pct),
      `Costo adquisición` = celda(base_sim$CAC_USD, s$CAC, fmt_usd2),
      `Ticket promedio` = celda(base_sim$Ticket_Prom, s$Ticket_Sim, fmt_usd2),
      Frecuencia = celda(base_sim$Frecuencia, s$Frec_Sim, fmt_dec1),
      `CLV cliente existente` = celda(base_sim$CLV_Existente_USD, s$CLV_Existente, fmt_usd2),
      `Customer Equity` = celda(s$CE_Hoy, s$CE, fmt_usd1)
    )
    # Total: promedios ponderados (recompra por clientes, CAC por nuevos,
    # frecuencia por clientes, ticket por transacciones, CLV por clientes existentes)
    C <- base_sim$Clientes; N <- base_sim$Clientes_Nuevos; vt <- valoracion |> filter(Annual == ANIO_SIM, Tier == "Tot")
    frec_sim <- sum(C * s$Frec_Sim) / sum(C)
    tick_sim <- sum(C * s$Frec_Sim * s$Ticket_Sim) / sum(C * s$Frec_Sim)
    total <- data.frame(check.names = FALSE,
      Tier = "Total",
      Recompra = celda(base_tot$Recompra, sum(s$Retenidos) / sum(C), fmt_pct),
      Churn = celda(1 - base_tot$Recompra, 1 - sum(s$Retenidos) / sum(C), fmt_pct),
      `Costo adquisición` = celda(vt$CAC_USD, sum(s$Inversion_CAC) / sum(N), fmt_usd2),
      `Ticket promedio` = celda(base_tot$Ticket_Prom, tick_sim, fmt_usd2),
      Frecuencia = celda(base_tot$Frecuencia, frec_sim, fmt_dec1),
      `CLV cliente existente` = celda(vt$CLV_Existente_USD, sum(s$CLV_Existente * (C - N)) / sum(C - N), fmt_usd2),
      `Customer Equity` = celda(sum(s$CE_Hoy), sum(s$CE), fmt_usd1)
    )
    bind_rows(tiers, total)
  }, sanitize.text.function = function(x) x, striped = TRUE, spacing = "xs", width = "100%", align = "l")

}

shinyApp(ui, server)