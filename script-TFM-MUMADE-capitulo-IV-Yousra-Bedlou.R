rm(list = ls())
options(stringsAsFactors = FALSE)
options(scipen = 999)
set.seed(123)

###########################################################################
# 0. CONTROL DE WARNINGS
###########################################################################

warnings_log = data.frame(
  Fecha_hora = character(0),
  Bloque = character(0),
  Contexto = character(0),
  Mensaje = character(0),
  stringsAsFactors = FALSE
)

registrar_warning = function(bloque, mensaje, contexto = "") {
  warnings_log <<- rbind(
    warnings_log,
    data.frame(
      Fecha_hora = as.character(Sys.time()),
      Bloque = as.character(bloque),
      Contexto = as.character(contexto),
      Mensaje = as.character(mensaje),
      stringsAsFactors = FALSE
    )
  )
}

ejecutar_con_warnings = function(expr, contexto = "", bloque = "R warning") {
  withCallingHandlers(
    expr,
    warning = function(w) {
      registrar_warning(bloque, conditionMessage(w), contexto)
      invokeRestart("muffleWarning")
    }
  )
}


# Convierte cualquier resultado problemático en un escalar seguro.
# Evita errores del tipo:
# "los argumentos implican un número diferente de filas: 1, 0"
# cuando algún optimizador devuelve NULL, numeric(0), character(0), etc.
escalar_num = function(x, default = NA_real_) {
  if (is.null(x) || length(x) == 0) return(default)
  x = suppressWarnings(as.numeric(x[1]))
  if (length(x) == 0 || is.na(x) || !is.finite(x)) return(default)
  x
}

escalar_chr = function(x, default = NA_character_) {
  if (is.null(x) || length(x) == 0) return(default)
  x = as.character(x[1])
  if (length(x) == 0) return(default)
  x
}

escalar_lgl = function(x, default = FALSE) {
  if (is.null(x) || length(x) == 0 || is.na(x[1])) return(default)
  as.logical(x[1])
}

etiqueta_arma = function(arma_order) {
  if (length(arma_order) < 2) return("Media constante")
  if (arma_order[1] == 1 && arma_order[2] == 0) return("AR(1)")
  if (arma_order[1] == 0 && arma_order[2] == 0) return("Media constante")
  if (arma_order[1] == 0 && arma_order[2] == 1) return("MA(1)")
  etiqueta_arma(arma_order)
}

fit_dcc_tiene_correlaciones = function(fit, k) {
  if (is.null(fit)) return(FALSE)
  ok = tryCatch({
    arr = rmgarch::rcor(fit)
    length(dim(arr)) == 3 &&
      dim(arr)[1] == k &&
      dim(arr)[2] == k &&
      dim(arr)[3] > 10 &&
      all(is.finite(arr[, , min(dim(arr)[3], 1)]))
  }, error = function(e) FALSE)
  escalar_lgl(ok, FALSE)
}

###########################################################################
# 1. PAQUETES
###########################################################################

paquetes = c(
  "dplyr", "tidyr", "lubridate", "ggplot2", "openxlsx", "zoo",
  "rugarch", "rmgarch", "ConnectednessApproach", "FinTS", "tibble", "scales"
)

instalar_si_falta = function(p) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, dependencies = TRUE)
  }
}

invisible(lapply(paquetes, instalar_si_falta))
invisible(lapply(paquetes, function(p) {
  ejecutar_con_warnings(
    library(p, character.only = TRUE),
    contexto = paste0("Carga paquete ", p),
    bloque = "Carga de paquetes"
  )
}))

###########################################################################
# 2. CONFIGURACIÓN GENERAL
###########################################################################

# Carpeta generada por el script del punto 6.
# El script del punto 6 debe haberse ejecutado antes y debe haber creado:
#   salidas_capituloII/retornos_muestra1.csv
#   salidas_capituloII/retornos_muestra2.csv
#
# Se deja también una opción alternativa por si en alguna versión anterior
# se llamó a la carpeta de otra manera.
opciones_dir_punto6 = c("salidas_capituloII", "salidas_punto6")
dir_punto6 = opciones_dir_punto6[dir.exists(opciones_dir_punto6)][1]

if (is.na(dir_punto6) || length(dir_punto6) == 0) {
  stop(paste0(
    "No se encuentra la carpeta de salida del punto 6.\n",
    "Ejecuta primero el script del punto 6.\n",
    "La carpeta esperada es: salidas_capituloII\n",
    "Dentro deben estar: retornos_muestra1.csv y retornos_muestra2.csv"
  ))
}

archivo_ret_m1 = file.path(dir_punto6, "retornos_muestra1.csv")
archivo_ret_m2 = file.path(dir_punto6, "retornos_muestra2.csv")

archivos_retornos_requeridos = c(archivo_ret_m1, archivo_ret_m2)
archivos_retornos_faltantes = archivos_retornos_requeridos[!file.exists(archivos_retornos_requeridos)]

if (length(archivos_retornos_faltantes) > 0) {
  stop(paste0(
    "La carpeta del punto 6 existe, pero faltan estos archivos:\n",
    paste0("- ", archivos_retornos_faltantes, collapse = "\n"),
    "\n\nVuelve a ejecutar el script del punto 6 y comprueba que termina correctamente."
  ))
}

dir_salida = "salidas_capituloIV"
dir_graficos = file.path(dir_salida, "graficos")
dir_csv = file.path(dir_salida, "csv")

if (!dir.exists(dir_salida)) dir.create(dir_salida, recursive = TRUE)
if (!dir.exists(dir_graficos)) dir.create(dir_graficos, recursive = TRUE)
if (!dir.exists(dir_csv)) dir.create(dir_csv, recursive = TRUE)

# Diebold-Yilmaz.
nlag_dy = 1
nfore_dy = 10
window_dy_preferida = 250
min_obs_subperiodo = 120

# Calidad de exportación para TFM: imágenes limpias para pegar en el documento.
dpi_graficos = 600

# Retornos.
# Si los retornos llegan en decimales tipo 0.01, se multiplican por 100.
# Si llegan ya en porcentaje tipo 1.00, no se modifican.
auto_escalar_retornos = TRUE
umbral_mediana_abs_decimal = 0.20

# DCC-GARCH.
# FALSE = rápido y robusto: para cuando encuentra un ajuste limpio.
# TRUE  = prueba todos los solvers aunque ya haya encontrado uno limpio.
dcc_probar_todos_los_solvers = FALSE

# Eventos financieros para referencia visual.
eventos_crisis = data.frame(
  Evento = c("Lehman", "COVID-19", "Ucrania"),
  Fecha = as.Date(c("2008-09-15", "2020-03-11", "2022-02-24")),
  stringsAsFactors = FALSE
)

###########################################################################
# 3. ESTILO GRÁFICO UNIFICADO - v17
###########################################################################

# Paleta general alineada con la temática:
# petróleo/cobre, bolsa/azul institucional, oro/dorado, bitcoin/naranja.
pal_activos = c(
  "WTI" = "#B76346",       # cobre/petróleo
  "S&P 500" = "#214F72",   # azul financiero
  "Oro" = "#C9A227",       # dorado
  "Bitcoin" = "#E2872B"    # naranja bitcoin
)

pal_tipo = c(
  "Retornos" = "#214F72",
  "Volatilidad GJR-GARCH" = "#A24C54"
)

pal_muestra = c(
  "Muestra 1" = "#214F72",
  "Muestra 2" = "#B76346"
)

# Colores para pares DCC: sobrios y distinguibles.
pal_pares_base = c(
  "#214F72", "#B76346", "#2C8C86", "#C9A227", "#6A5B83", "#455A64",
  "#789262", "#D56D5C", "#4D7EA8", "#8A817C"
)

# Paleta específica de heatmaps: negativa = terracota, neutra = marfil,
# positiva = azul petróleo. En los heatmaps se usa escala fija [-1, 1].
heat_low = "#C85C46"
heat_mid = "#F8F3EA"
heat_high = "#1F6F82"

color_fondo = "#FFFFFF"
color_panel = "#FFFFFF"
color_grid = "#E8E1D6"
color_marco_activo = "#EFE8DC"
color_texto = "#20242A"
color_subtexto = "#535A63"
color_cero = "#4E535A"

# Estilo final igual al punto 6, pero con letra y números algo mayores.
# theme() usa puntos; geom_text() usa mm.
tamano_texto_tfm_pt = 16
tamano_texto_tfm_mm = tamano_texto_tfm_pt / 2.845276
tamano_valores_tfm_mm = tamano_texto_tfm_mm * 0.96
tamano_heatmap_tfm_mm = tamano_texto_tfm_mm * 1.18
tamano_etiqueta_banda_tfm_mm = tamano_texto_tfm_mm * 0.86

# Solo se marcan los tres episodios principales del TFM.
# La crisis financiera global usa violeta-gris más visible en impresión.
# No se sombrean todos los gráficos: las bandas se usan solo donde ayudan a interpretar episodios de tensión.
eventos_bandas = data.frame(
  Evento = c(
    "Crisis financiera global",
    "COVID-19",
    "Tensión Rusia-Ucrania"
  ),
  Inicio = as.Date(c("2007-08-01", "2020-02-20", "2022-02-24")),
  Fin    = as.Date(c("2009-06-30", "2021-12-31", "2024-12-31")),
  Color  = c("#B9B4CE", "#F2CDBD", "#C9DCEB"),
  Alpha  = c(0.28, 0.22, 0.22),
  Etiqueta_corta = c("Crisis\nfinanciera\nglobal", "COVID-19", "Tensión\nRusia-Ucrania"),
  stringsAsFactors = FALSE
)

eventos_lineas = data.frame(
  Evento = c("Lehman", "COVID-19", "Tensión Rusia-Ucrania"),
  Fecha = as.Date(c("2008-09-15", "2020-03-11", "2022-02-24")),
  stringsAsFactors = FALSE
)

caption_eventos = NULL

theme_tfm = function(base_size = tamano_texto_tfm_pt) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background = element_rect(fill = color_fondo, color = color_fondo),
      panel.background = element_rect(fill = color_fondo, color = color_fondo),
      legend.background = element_rect(fill = color_fondo, color = color_fondo),
      legend.key = element_rect(fill = color_fondo, color = color_fondo),
      legend.box.background = element_rect(fill = color_fondo, color = color_fondo),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_line(color = color_grid, linewidth = 0.25),
      panel.grid.major.y = element_line(color = color_grid, linewidth = 0.25),
      axis.title = element_text(color = color_texto, size = base_size, face = "plain"),
      axis.text = element_text(color = color_texto, size = base_size, face = "plain"),
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      plot.caption = element_blank(),
      strip.text = element_text(color = color_texto, face = "bold", size = base_size),
      strip.background = element_rect(fill = color_marco_activo, color = NA),
      legend.position = "bottom",
      legend.title = element_blank(),
      legend.text = element_text(color = color_texto, size = base_size),
      panel.spacing = grid::unit(1.45, "lines"),
      plot.margin = margin(t = 8, r = 10, b = 8, l = 10)
    )
}


# Inserta bandas y líneas por debajo de las series, para que no tapen el gráfico.
# Además limpia nombres de capas para evitar errores por capas duplicadas en ggplot2.
insertar_capas_inicio = function(g, capas) {
  if (is.null(capas) || length(capas) == 0) return(g)
  if (!is.list(capas)) capas = list(capas)
  names(capas) = NULL
  if (!is.null(g$layers)) names(g$layers) = NULL
  g$layers = c(capas, g$layers)
  names(g$layers) = NULL
  g
}

escala_fecha_tfm = function(limits = NULL) {
  # Sin expansión lateral: evita espacios vacíos al insertar los gráficos en Word.
  scale_x_date(
    limits = limits,
    date_breaks = "2 years",
    date_labels = "%Y",
    expand = expansion(mult = c(0, 0))
  )
}

rango_fecha_datos = function(df, col = "Fecha") {
  ff = as.Date(df[[col]])
  c(min(ff, na.rm = TRUE), max(ff, na.rm = TRUE))
}

# Añade bandas de crisis a cualquier gráfico temporal.
# Usa geom_rect() y geom_text() para evitar fondos o bordes en las etiquetas.
anadir_bandas_eventos = function(g, fecha_min = NULL, fecha_max = NULL, etiquetas = FALSE) {
  ev = eventos_bandas
  if (!is.null(fecha_min)) ev = ev %>% filter(Fin >= as.Date(fecha_min))
  if (!is.null(fecha_max)) ev = ev %>% filter(Inicio <= as.Date(fecha_max))
  if (nrow(ev) == 0) return(g)

  ev = ev %>%
    mutate(X = Inicio + (Fin - Inicio) / 2)

  capas = list()
  for (i in seq_len(nrow(ev))) {
    capas[[length(capas) + 1]] = geom_rect(
      data = ev[i, , drop = FALSE],
      aes(xmin = Inicio, xmax = Fin, ymin = -Inf, ymax = Inf),
      inherit.aes = FALSE,
      fill = ev$Color[i],
      alpha = ev$Alpha[i],
      color = NA,
      show.legend = FALSE
    )
  }

  ev_line = eventos_lineas
  if (!is.null(fecha_min)) ev_line = ev_line %>% filter(Fecha >= as.Date(fecha_min))
  if (!is.null(fecha_max)) ev_line = ev_line %>% filter(Fecha <= as.Date(fecha_max))
  if (nrow(ev_line) > 0) {
    capas[[length(capas) + 1]] = geom_vline(
      data = ev_line,
      aes(xintercept = Fecha),
      inherit.aes = FALSE,
      linetype = "dotted",
      linewidth = 0.32,
      alpha = 0.55,
      color = "#5F6670",
      show.legend = FALSE
    )
  }

  g = insertar_capas_inicio(g, capas)

  if (etiquetas) {
    g = g + geom_text(
      data = ev,
      aes(x = X, y = Inf, label = Evento),
      inherit.aes = FALSE,
      vjust = 1.18,
      size = tamano_etiqueta_banda_tfm_mm,
      alpha = 0.95,
      color = "#343A40",
      fontface = "bold",
      show.legend = FALSE
    )
  }

  g
}

# Añade solo líneas verticales de eventos. Se usa en DCC cuando interesa
# ubicar los episodios sin ensuciar el gráfico con bandas.
anadir_lineas_eventos = function(g, fecha_min = NULL, fecha_max = NULL, etiquetas = FALSE) {
  ev_line = eventos_lineas
  if (!is.null(fecha_min)) ev_line = ev_line %>% filter(Fecha >= as.Date(fecha_min))
  if (!is.null(fecha_max)) ev_line = ev_line %>% filter(Fecha <= as.Date(fecha_max))
  if (nrow(ev_line) == 0) return(g)

  capa_linea = geom_vline(
    data = ev_line,
    aes(xintercept = Fecha),
    inherit.aes = FALSE,
    linetype = "dotted",
    linewidth = 0.42,
    alpha = 0.55,
    color = "#5F6670",
    show.legend = FALSE
  )

  g = insertar_capas_inicio(g, list(capa_linea))

  if (etiquetas) {
    g = g + geom_text(
      data = ev_line,
      aes(x = Fecha, y = Inf, label = Evento),
      inherit.aes = FALSE,
      vjust = 1.16,
      size = tamano_etiqueta_banda_tfm_mm,
      alpha = 0.95,
      color = "#343A40",
      fontface = "bold",
      show.legend = FALSE
    )
  }
  g
}

# Etiquetas abreviadas para que no se salgan al insertar los gráficos en Word.
etiqueta_subperiodo_corta = function(x) {
  dplyr::case_when(
    grepl("2006-2009", x) ~ "2006-09\nGFC + petróleo",
    grepl("2010-2012", x) ~ "2010-12\nDeuda europea",
    grepl("2013-2019", x) ~ "2013-19\nPre-COVID",
    grepl("2020-2021", x) ~ "2020-21\nCOVID-19",
    grepl("2022-2026", x) & grepl("Guerra Ucrania", x) ~ "2022-26\nRusia-Ucrania",
    grepl("2014-2016", x) ~ "2014-16\nBTC + petróleo",
    grepl("2017-2019", x) ~ "2017-19\nPre-COVID",
    grepl("2022-2026", x) ~ "2022-26\nRusia-Ucrania",
    TRUE ~ gsub(", ", "\n", x)
  )
}

niveles_subperiodo_cortos = function(x) {
  y = etiqueta_subperiodo_corta(as.character(x))
  y = y[!is.na(y)]
  unique(y)
}

factor_subperiodo_corto = function(x, niveles_originales = NULL, invertir = FALSE) {
  valores = etiqueta_subperiodo_corta(as.character(x))
  niveles = if (is.null(niveles_originales)) {
    unique(valores[!is.na(valores)])
  } else {
    niveles_subperiodo_cortos(niveles_originales)
  }
  if (invertir) niveles = rev(niveles)
  factor(valores, levels = niveles)
}

rango_muestra = function(muestra_obj) {
  if (muestra_obj == "Muestra 1") return(c(min(prep_m1$fechas), max(prep_m1$fechas)))
  if (muestra_obj == "Muestra 2") return(c(min(prep_m2$fechas), max(prep_m2$fechas)))
  c(NA, NA)
}

# Compatibilidad con nombres antiguos del script.
anadir_eventos = function(g, fecha_min = NULL, fecha_max = NULL) {
  anadir_bandas_eventos(g, fecha_min, fecha_max, etiquetas = FALSE)
}

crear_eventos_por_muestra = function(datos_con_fecha) {
  if (is.null(datos_con_fecha) || nrow(datos_con_fecha) == 0) return(eventos_lineas[0, ])
  rangos = datos_con_fecha %>%
    mutate(Fecha = as.Date(Fecha)) %>%
    group_by(Muestra) %>%
    summarise(
      Fecha_inicio = min(Fecha, na.rm = TRUE),
      Fecha_fin = max(Fecha, na.rm = TRUE),
      .groups = "drop"
    )
  rangos %>%
    tidyr::crossing(eventos_lineas) %>%
    filter(Fecha >= Fecha_inicio, Fecha <= Fecha_fin)
}

# Bandas por muestra: útil cuando se muestran Muestra 1 y Muestra 2 juntas
# con el mismo eje temporal. Así no se dibujan crisis fuera del periodo real
# de cada muestra.
crear_bandas_por_muestra = function(datos_con_fecha) {
  if (is.null(datos_con_fecha) || nrow(datos_con_fecha) == 0) return(eventos_bandas[0, ])
  rangos = datos_con_fecha %>%
    mutate(Fecha = as.Date(Fecha)) %>%
    group_by(Muestra) %>%
    summarise(
      Fecha_inicio = min(Fecha, na.rm = TRUE),
      Fecha_fin = max(Fecha, na.rm = TRUE),
      .groups = "drop"
    )
  rangos %>%
    tidyr::crossing(eventos_bandas) %>%
    filter(Fin >= Fecha_inicio, Inicio <= Fecha_fin) %>%
    mutate(
      Inicio = pmax(Inicio, Fecha_inicio),
      Fin = pmin(Fin, Fecha_fin),
      X = Inicio + (Fin - Inicio) / 2
    )
}

anadir_bandas_eventos_por_muestra = function(g, datos_con_fecha, etiquetas = FALSE) {
  ev = crear_bandas_por_muestra(datos_con_fecha)
  if (nrow(ev) == 0) return(g)

  ev = ev %>% mutate(Color_alpha = Alpha)

  capas = list()
  for (i in seq_len(nrow(ev))) {
    capas[[length(capas) + 1]] = geom_rect(
      data = ev[i, , drop = FALSE],
      aes(xmin = Inicio, xmax = Fin, ymin = -Inf, ymax = Inf),
      inherit.aes = FALSE,
      fill = ev$Color[i],
      alpha = ev$Alpha[i],
      color = NA,
      show.legend = FALSE
    )
  }

  ev_line = datos_con_fecha %>%
    mutate(Fecha = as.Date(Fecha)) %>%
    group_by(Muestra) %>%
    summarise(
      Fecha_inicio = min(Fecha, na.rm = TRUE),
      Fecha_fin = max(Fecha, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    tidyr::crossing(eventos_lineas) %>%
    filter(Fecha >= Fecha_inicio, Fecha <= Fecha_fin)

  if (nrow(ev_line) > 0) {
    capas[[length(capas) + 1]] = geom_vline(
      data = ev_line,
      aes(xintercept = Fecha),
      inherit.aes = FALSE,
      linetype = "dotted",
      linewidth = 0.32,
      alpha = 0.55,
      color = "#5F6670",
      show.legend = FALSE
    )
  }

  g = insertar_capas_inicio(g, capas)

  if (etiquetas && nrow(ev) > 0) {
    g = g + geom_text(
      data = ev,
      aes(x = X, y = Inf, label = Evento),
      inherit.aes = FALSE,
      vjust = 1.18,
      size = tamano_etiqueta_banda_tfm_mm,
      alpha = 0.95,
      color = "#343A40",
      fontface = "bold",
      show.legend = FALSE
    )
  }
  g
}


preparar_etiquetas_bandas = function(datos_plot, variable_y, facet_var = NULL,
                                     fecha_var = "Fecha", fecha_min = NULL, fecha_max = NULL,
                                     margen_etiqueta = 0.08, margen_superior = 0.42) {
  if (is.null(datos_plot) || nrow(datos_plot) == 0) return(NULL)
  if (!(variable_y %in% names(datos_plot)) || !(fecha_var %in% names(datos_plot))) return(NULL)

  datos_tmp = datos_plot %>%
    mutate(Fecha_tmp_bandas = as.Date(.data[[fecha_var]]))

  if (is.null(fecha_min)) fecha_min = min(datos_tmp$Fecha_tmp_bandas, na.rm = TRUE)
  if (is.null(fecha_max)) fecha_max = max(datos_tmp$Fecha_tmp_bandas, na.rm = TRUE)

  episodios_plot = eventos_bandas %>%
    filter(Fin >= as.Date(fecha_min), Inicio <= as.Date(fecha_max)) %>%
    mutate(
      Inicio_plot = as.Date(pmax(as.numeric(Inicio), as.numeric(fecha_min)), origin = "1970-01-01"),
      Fin_plot    = as.Date(pmin(as.numeric(Fin),    as.numeric(fecha_max)), origin = "1970-01-01"),
      Centro      = Inicio_plot + floor(as.numeric(Fin_plot - Inicio_plot) / 2)
    ) %>%
    filter(Inicio_plot <= Fin_plot)

  if (nrow(episodios_plot) == 0) return(NULL)

  if (!is.null(facet_var) && facet_var %in% names(datos_tmp)) {
    y_pos = datos_tmp %>%
      filter(!is.na(.data[[variable_y]]), is.finite(.data[[variable_y]])) %>%
      group_by(.data[[facet_var]]) %>%
      summarise(
        y_min = min(.data[[variable_y]], na.rm = TRUE),
        y_max = max(.data[[variable_y]], na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        y_span = y_max - y_min,
        y_span = ifelse(!is.finite(y_span) | y_span <= 0, pmax(abs(y_max), 1), y_span),
        y_ref = pmax(y_span, pmax(abs(y_max), 1)),
        y_blank = y_max + margen_superior * y_ref,
        y_label = y_max + margen_superior * y_ref,
        Fecha = as.Date(fecha_min)
      )
    etiquetas = tidyr::crossing(y_pos, episodios_plot)
  } else {
    datos_y = datos_tmp %>% filter(!is.na(.data[[variable_y]]), is.finite(.data[[variable_y]]))
    if (nrow(datos_y) == 0) return(NULL)
    y_min = min(datos_y[[variable_y]], na.rm = TRUE)
    y_max = max(datos_y[[variable_y]], na.rm = TRUE)
    y_span = y_max - y_min
    if (!is.finite(y_span) || y_span <= 0) y_span = max(abs(y_max), 1)
    y_ref = max(y_span, abs(y_max), 1)
    y_pos = data.frame(
      y_blank = y_max + margen_superior * y_ref,
      y_label = y_max + margen_superior * y_ref,
      Fecha = as.Date(fecha_min)
    )
    etiquetas = tidyr::crossing(y_pos, episodios_plot)
  }

  list(etiquetas = etiquetas, limites = y_pos)
}

anadir_etiquetas_bandas = function(g, datos_plot, variable_y, facet_var = NULL,
                                   fecha_min = NULL, fecha_max = NULL,
                                   margen_etiqueta = 0.08, margen_superior = 0.42) {
  anot = preparar_etiquetas_bandas(
    datos_plot = datos_plot,
    variable_y = variable_y,
    facet_var = facet_var,
    fecha_min = fecha_min,
    fecha_max = fecha_max,
    margen_etiqueta = margen_etiqueta,
    margen_superior = margen_superior
  )
  if (is.null(anot)) return(g)

  g = g +
    geom_blank(
      data = anot$limites,
      aes(x = Fecha, y = y_blank),
      inherit.aes = FALSE
    ) +
    geom_text(
      data = anot$etiquetas,
      aes(x = Centro, y = y_label, label = Etiqueta_corta),
      inherit.aes = FALSE,
      color = "#3F4650",
      fontface = "bold",
      size = tamano_etiqueta_banda_tfm_mm,
      lineheight = 0.90,
      hjust = 0.5,
      vjust = 1,
      show.legend = FALSE
    )
  g
}

preparar_etiquetas_bandas_por_muestra = function(datos_con_fecha, variable_y,
                                                 margen_etiqueta = 0.08,
                                                 margen_superior = 0.42) {
  if (is.null(datos_con_fecha) || nrow(datos_con_fecha) == 0) return(NULL)
  if (!(variable_y %in% names(datos_con_fecha)) || !("Muestra" %in% names(datos_con_fecha))) return(NULL)

  ev = crear_bandas_por_muestra(datos_con_fecha)
  if (nrow(ev) == 0) return(NULL)
  ev = ev %>% mutate(Centro = Inicio + floor(as.numeric(Fin - Inicio) / 2))

  y_pos = datos_con_fecha %>%
    mutate(Fecha = as.Date(Fecha)) %>%
    filter(!is.na(.data[[variable_y]]), is.finite(.data[[variable_y]])) %>%
    group_by(Muestra) %>%
    summarise(
      y_min = min(.data[[variable_y]], na.rm = TRUE),
      y_max = max(.data[[variable_y]], na.rm = TRUE),
      Fecha = min(Fecha, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      y_span = y_max - y_min,
      y_span = ifelse(!is.finite(y_span) | y_span <= 0, pmax(abs(y_max), 1), y_span),
      y_ref = pmax(y_span, pmax(abs(y_max), 1)),
      y_blank = y_max + margen_superior * y_ref,
      y_label = y_max + margen_superior * y_ref
    )

  etiquetas = ev %>% left_join(y_pos, by = "Muestra")
  list(etiquetas = etiquetas, limites = y_pos)
}

anadir_etiquetas_bandas_por_muestra = function(g, datos_con_fecha, variable_y,
                                               margen_etiqueta = 0.08,
                                               margen_superior = 0.42) {
  anot = preparar_etiquetas_bandas_por_muestra(
    datos_con_fecha = datos_con_fecha,
    variable_y = variable_y,
    margen_etiqueta = margen_etiqueta,
    margen_superior = margen_superior
  )
  if (is.null(anot)) return(g)

  g = g +
    geom_blank(
      data = anot$limites,
      aes(x = Fecha, y = y_blank),
      inherit.aes = FALSE
    ) +
    geom_text(
      data = anot$etiquetas,
      aes(x = Centro, y = y_label, label = Etiqueta_corta),
      inherit.aes = FALSE,
      color = "#3F4650",
      fontface = "bold",
      size = tamano_etiqueta_banda_tfm_mm,
      lineheight = 0.90,
      hjust = 0.5,
      vjust = 1,
      show.legend = FALSE
    )
  g
}

guardar_grafico = function(grafico, nombre, ancho = 14, alto = 8, dpi = dpi_graficos) {
  ruta_png = file.path(dir_graficos, nombre)
  ruta_tiff = sub("\\.png$", ".tiff", ruta_png)
  ruta_pdf = sub("\\.png$", ".pdf", ruta_png)
  ruta_svg = sub("\\.png$", ".svg", ruta_png)

  grafico = grafico +
    labs(title = NULL, subtitle = NULL, caption = NULL) +
    theme(
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      plot.caption = element_blank(),
      plot.background = element_rect(fill = color_fondo, color = color_fondo),
      panel.background = element_rect(fill = color_fondo, color = color_fondo),
      legend.background = element_rect(fill = color_fondo, color = color_fondo),
      legend.key = element_rect(fill = color_fondo, color = color_fondo),
      legend.box.background = element_rect(fill = color_fondo, color = color_fondo)
    )
  grafico$layers = unname(grafico$layers)

  if (requireNamespace("ragg", quietly = TRUE)) {
    ejecutar_con_warnings(
      ggplot2::ggsave(filename = ruta_png, plot = grafico, width = ancho, height = alto,
                      units = "in", dpi = dpi, bg = color_fondo, limitsize = FALSE,
                      device = ragg::agg_png),
      contexto = paste0("Guardar PNG: ", basename(ruta_png)),
      bloque = "Gráficos"
    )
  } else {
    ejecutar_con_warnings(
      ggplot2::ggsave(filename = ruta_png, plot = grafico, width = ancho, height = alto,
                      units = "in", dpi = dpi, bg = color_fondo, limitsize = FALSE),
      contexto = paste0("Guardar PNG: ", basename(ruta_png)),
      bloque = "Gráficos"
    )
  }

  if (requireNamespace("ragg", quietly = TRUE)) {
    ejecutar_con_warnings(
      ggplot2::ggsave(filename = ruta_tiff, plot = grafico, width = ancho, height = alto,
                      units = "in", dpi = dpi, bg = color_fondo, limitsize = FALSE,
                      device = ragg::agg_tiff, compression = "lzw"),
      contexto = paste0("Guardar TIFF: ", basename(ruta_tiff)),
      bloque = "Gráficos"
    )
  } else {
    ejecutar_con_warnings(
      ggplot2::ggsave(filename = ruta_tiff, plot = grafico, width = ancho, height = alto,
                      units = "in", dpi = dpi, bg = color_fondo, limitsize = FALSE,
                      device = "tiff", compression = "lzw"),
      contexto = paste0("Guardar TIFF: ", basename(ruta_tiff)),
      bloque = "Gráficos"
    )
  }

  dispositivo_pdf = if (capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf
  ejecutar_con_warnings(
    ggplot2::ggsave(filename = ruta_pdf, plot = grafico, width = ancho, height = alto,
                    units = "in", bg = color_fondo, limitsize = FALSE,
                    device = dispositivo_pdf),
    contexto = paste0("Guardar PDF: ", basename(ruta_pdf)),
    bloque = "Gráficos"
  )

  if (requireNamespace("svglite", quietly = TRUE)) {
    ejecutar_con_warnings(
      ggplot2::ggsave(filename = ruta_svg, plot = grafico, width = ancho, height = alto,
                      units = "in", bg = color_fondo, limitsize = FALSE,
                      device = svglite::svglite),
      contexto = paste0("Guardar SVG: ", basename(ruta_svg)),
      bloque = "Gráficos"
    )
  }

  data.frame(
    Archivo_PNG = ruta_png,
    Archivo_TIFF = ruta_tiff,
    Archivo_PDF = ruta_pdf,
    Archivo_SVG = if (file.exists(ruta_svg)) ruta_svg else NA_character_,
    DPI = dpi,
    Pixeles_PNG_TIFF = paste0(round(ancho * dpi), " x ", round(alto * dpi)),
    stringsAsFactors = FALSE
  )
}

###########################################################################
# 4. FUNCIONES DE APOYO
###########################################################################

resolver_archivo = function(ruta, etiqueta) {
  if (file.exists(ruta)) return(ruta)
  cat("\nNo encuentro ", ruta, " para ", etiqueta, ".\n", sep = "")
  cat("Selecciona manualmente el archivo CSV correspondiente.\n")
  ruta_manual = file.choose()
  if (!file.exists(ruta_manual)) stop(paste0("No se pudo localizar el archivo de ", etiqueta))
  ruta_manual
}

limpiar_nombre_activo = function(x) {
  x = gsub("^r_", "", x)
  dplyr::recode(
    x,
    "WTI" = "WTI",
    "SP500" = "S&P 500",
    "SP_500" = "S&P 500",
    "S.P.500" = "S&P 500",
    "Oro" = "Oro",
    "Gold" = "Oro",
    "GOLD" = "Oro",
    "Bitcoin" = "Bitcoin",
    "BTC" = "Bitcoin",
    .default = x
  )
}

nombre_corto = function(x) {
  x = gsub("S&P 500", "SP500", x, fixed = TRUE)
  x = gsub("GJR-GARCH", "GJR", x, fixed = TRUE)
  x = gsub("[^A-Za-z0-9_]+", "_", x)
  substr(x, 1, 31)
}

nombre_hoja = function(x, usados = character(0)) {
  x = gsub("[^A-Za-z0-9_]+", "_", x)
  x = substr(x, 1, 31)
  base = x
  i = 1
  while (x %in% usados) {
    suf = paste0("_", i)
    x = substr(base, 1, 31 - nchar(suf))
    x = paste0(x, suf)
    i = i + 1
  }
  x
}

sig_estrellas = function(p) {
  dplyr::case_when(
    is.na(p) ~ "",
    p < 0.01 ~ "***",
    p < 0.05 ~ "**",
    p < 0.10 ~ "*",
    TRUE ~ "n.s."
  )
}

# Se eliminan las redefiniciones antiguas de anadir_eventos() y crear_eventos_por_muestra().
# Las versiones válidas son las del bloque de estilo gráfico unificado.

leer_retornos = function(ruta, nombre_muestra) {
  ruta = resolver_archivo(ruta, nombre_muestra)
  datos = read.csv(ruta, stringsAsFactors = FALSE, check.names = FALSE)
  if (!"Fecha" %in% names(datos)) stop(paste0(nombre_muestra, ": falta columna Fecha."))
  datos$Fecha = as.Date(datos$Fecha)
  cols_r = grep("^r_", names(datos), value = TRUE)
  if (length(cols_r) < 2) stop(paste0(nombre_muestra, ": no se detectan columnas de retornos r_*."))
  datos = datos %>% arrange(Fecha)
  if (any(duplicated(datos$Fecha))) stop(paste0(nombre_muestra, ": hay fechas duplicadas."))
  datos
}

preparar_matriz_retornos = function(retornos, nombre_muestra) {
  cols_r = grep("^r_", names(retornos), value = TRUE)
  mat = retornos[, cols_r, drop = FALSE]
  names(mat) = gsub("^r_", "", names(mat))
  mat = as.data.frame(lapply(mat, as.numeric))

  fechas = retornos$Fecha
  subp = if ("Subperiodo" %in% names(retornos)) retornos$Subperiodo else rep("Muestra completa", nrow(retornos))

  ok = complete.cases(mat) & apply(as.matrix(mat), 1, function(z) all(is.finite(z)))
  eliminadas = sum(!ok)
  if (eliminadas > 0) {
    registrar_warning(
      "Preparación de matriz",
      paste0(nombre_muestra, ": se eliminan ", eliminadas, " filas con NA/Inf antes de modelizar."),
      contexto = nombre_muestra
    )
  }

  mat = mat[ok, , drop = FALSE]
  fechas = fechas[ok]
  subp = subp[ok]

  med_abs = median(abs(as.matrix(mat)), na.rm = TRUE)
  escala = "Sin cambio: retornos tratados como porcentaje"

  if (auto_escalar_retornos && is.finite(med_abs) && med_abs < umbral_mediana_abs_decimal) {
    mat = mat * 100
    escala = "Multiplicado por 100: retornos detectados en decimales"
    registrar_warning(
      "Escalado retornos",
      paste0(nombre_muestra, ": mediana |retorno| = ", round(med_abs, 6),
             ". Se multiplican retornos por 100 para estimar GARCH/DCC con mayor estabilidad numérica."),
      contexto = nombre_muestra
    )
  }

  if (nrow(mat) < 250) {
    registrar_warning("Preparación de matriz", paste0(nombre_muestra, ": muestra corta para modelos dinámicos."), nombre_muestra)
  }

  list(
    mat = as.matrix(mat),
    df = as.data.frame(mat),
    fechas = fechas,
    subperiodo = subp,
    activos = colnames(mat),
    n = nrow(mat),
    k = ncol(mat),
    mediana_abs_retorno = med_abs,
    escala_aplicada = escala
  )
}

orden_subperiodos = function(prep) {
  unique(prep$subperiodo[order(prep$fechas)])
}

###########################################################################
# 5. GJR-GARCH(1,1)
###########################################################################

crear_spec_gjr = function(distribution = "std", arma_order = c(1, 0)) {
  rugarch::ugarchspec(
    variance.model = list(
      model = "gjrGARCH",
      garchOrder = c(1, 1)
    ),
    mean.model = list(
      armaOrder = arma_order,
      include.mean = TRUE
    ),
    distribution.model = distribution
  )
}

crear_spec_sgarch = function(distribution = "std", arma_order = c(1, 0)) {
  rugarch::ugarchspec(
    variance.model = list(
      model = "sGARCH",
      garchOrder = c(1, 1)
    ),
    mean.model = list(
      armaOrder = arma_order,
      include.mean = TRUE
    ),
    distribution.model = distribution
  )
}

control_solver_ugarch = function(solver) {
  if (solver == "nlminb") return(list(trace = 0, eval.max = 5000, iter.max = 5000))
  if (solver == "solnp") return(list(trace = 0, tol = 1e-7, delta = 1e-7))
  if (solver == "lbfgs") return(list(trace = 0, maxit = 5000))
  list(trace = 0)
}

fit_ugarch_generico = function(serie, activo, muestra, modelo_var = "gjrGARCH") {
  distribuciones = c("std", "sstd", "norm")
  arma_orders = list(c(1, 0))
  solvers = c("hybrid", "solnp", "nlminb", "lbfgs")

  ultimo_error = NULL

  for (arma_order in arma_orders) {
    for (dist in distribuciones) {
      spec = if (modelo_var == "gjrGARCH") {
        crear_spec_gjr(distribution = dist, arma_order = arma_order)
      } else {
        crear_spec_sgarch(distribution = dist, arma_order = arma_order)
      }

      for (solv in solvers) {
        fit = tryCatch(
          ejecutar_con_warnings(
            rugarch::ugarchfit(
              spec = spec,
              data = serie,
              solver = solv,
              fit.control = list(stationarity = 1),
              solver.control = control_solver_ugarch(solv)
            ),
            contexto = paste0(etiqueta_arma(arma_order), "-",
                              modelo_var, " ", muestra, " - ", activo,
                              " - ", dist, " - ", solv),
            bloque = "GARCH"
          ),
          error = function(e) {
            ultimo_error <<- e$message
            NULL
          }
        )

        if (!is.null(fit)) {
          conv = tryCatch(fit@fit$convergence, error = function(e) NA_integer_)
          if (is.na(conv) || conv == 0) {
            attr(fit, "distribucion_usada") = dist
            attr(fit, "solver_usado") = solv
            attr(fit, "arma_order_usado") = etiqueta_arma(arma_order)
            attr(fit, "modelo_varianza") = modelo_var
            return(fit)
          }
        }
      }
    }
  }

  stop(paste0("No converge ", modelo_var, " para ", activo, " en ", muestra,
              ". Último error: ", ultimo_error))
}

fit_ugarch_robusto = function(serie, activo, muestra) {
  fit_ugarch_generico(serie, activo, muestra, modelo_var = "gjrGARCH")
}

fit_sgarch_robusto = function(serie, activo, muestra) {
  fit_ugarch_generico(serie, activo, muestra, modelo_var = "sGARCH")
}

extraer_parametros_gjr = function(fit, activo, muestra) {
  co = coef(fit)
  matcoef = tryCatch(fit@fit$robust.matcoef, error = function(e) NULL)
  if (is.null(matcoef)) matcoef = tryCatch(fit@fit$matcoef, error = function(e) NULL)

  obtener = function(nombre) if (nombre %in% names(co)) as.numeric(co[nombre]) else NA_real_
  pvalor = function(nombre) {
    if (is.null(matcoef)) return(NA_real_)
    if (!nombre %in% rownames(matcoef)) return(NA_real_)
    colp = grep("Pr", colnames(matcoef), value = TRUE)
    if (length(colp) == 0) return(NA_real_)
    as.numeric(matcoef[nombre, colp[1]])
  }

  alpha = obtener("alpha1")
  beta = obtener("beta1")
  gamma = obtener("gamma1")
  p_gamma = pvalor("gamma1")
  persistencia_aprox = alpha + beta + 0.5 * gamma

  ic = tryCatch(rugarch::infocriteria(fit), error = function(e) rep(NA_real_, 4))
  names(ic) = c("Akaike", "Bayes", "Shibata", "Hannan_Quinn")

  interpretacion_gamma = dplyr::case_when(
    is.na(gamma) | is.na(p_gamma) ~ "No evaluable",
    p_gamma < 0.05 & gamma > 0 ~ "Asimetría positiva significativa",
    p_gamma < 0.05 & gamma < 0 ~ "Asimetría negativa significativa",
    TRUE ~ "No evidencia robusta de asimetría"
  )

  data.frame(
    Muestra = muestra,
    Activo = limpiar_nombre_activo(activo),
    Distribucion = attr(fit, "distribucion_usada"),
    Modelo_media = attr(fit, "arma_order_usado"),
    Solver = attr(fit, "solver_usado"),
    Convergencia = tryCatch(fit@fit$convergence, error = function(e) NA_integer_),
    mu = obtener("mu"),
    ar1 = obtener("ar1"),
    ma1 = obtener("ma1"),
    omega = obtener("omega"),
    alpha1 = alpha,
    beta1 = beta,
    gamma1 = gamma,
    shape = obtener("shape"),
    skew = obtener("skew"),
    p_mu = pvalor("mu"),
    p_ar1 = pvalor("ar1"),
    p_ma1 = pvalor("ma1"),
    p_omega = pvalor("omega"),
    p_alpha1 = pvalor("alpha1"),
    p_beta1 = pvalor("beta1"),
    p_gamma1 = p_gamma,
    sig_gamma1 = sig_estrellas(p_gamma),
    gamma_significativo_5pct = ifelse(!is.na(p_gamma), p_gamma < 0.05, NA),
    Interpretacion_gamma_TFM = interpretacion_gamma,
    Persistencia_aprox = persistencia_aprox,
    Distancia_a_uno = 1 - persistencia_aprox,
    Persistencia_clase = dplyr::case_when(
      is.na(persistencia_aprox) ~ "No evaluable",
      persistencia_aprox >= 1 ~ "Muy alta/no estacionaria aproximada",
      persistencia_aprox >= 0.98 ~ "Muy alta",
      persistencia_aprox >= 0.90 ~ "Alta",
      TRUE ~ "Moderada"
    ),
    LogLik = tryCatch(likelihood(fit), error = function(e) NA_real_),
    AIC = as.numeric(ic["Akaike"]),
    BIC = as.numeric(ic["Bayes"]),
    stringsAsFactors = FALSE
  )
}

extraer_parametros_sgarch = function(fit, activo, muestra) {
  co = coef(fit)
  obtener = function(nombre) if (nombre %in% names(co)) as.numeric(co[nombre]) else NA_real_
  ic = tryCatch(rugarch::infocriteria(fit), error = function(e) rep(NA_real_, 4))
  names(ic) = c("Akaike", "Bayes", "Shibata", "Hannan_Quinn")

  data.frame(
    Muestra = muestra,
    Activo = limpiar_nombre_activo(activo),
    Modelo = "sGARCH(1,1)",
    Distribucion = attr(fit, "distribucion_usada"),
    Modelo_media = attr(fit, "arma_order_usado"),
    Solver = attr(fit, "solver_usado"),
    Convergencia = tryCatch(fit@fit$convergence, error = function(e) NA_integer_),
    omega = obtener("omega"),
    alpha1 = obtener("alpha1"),
    beta1 = obtener("beta1"),
    Persistencia = obtener("alpha1") + obtener("beta1"),
    LogLik = tryCatch(likelihood(fit), error = function(e) NA_real_),
    AIC = as.numeric(ic["Akaike"]),
    BIC = as.numeric(ic["Bayes"]),
    stringsAsFactors = FALSE
  )
}

extraer_diagnosticos_gjr = function(fit, activo, muestra) {
  res = residuals(fit, standardize = TRUE)
  res = as.numeric(na.omit(res))

  if (length(res) < 50) {
    return(data.frame(
      Muestra = muestra,
      Activo = limpiar_nombre_activo(activo),
      LjungBox_res_p20 = NA_real_,
      LjungBox_res2_p20 = NA_real_,
      ARCH_LM_p12 = NA_real_,
      Diagnostico = "Serie insuficiente para diagnóstico",
      stringsAsFactors = FALSE
    ))
  }

  lb1 = tryCatch(Box.test(res, lag = 20, type = "Ljung-Box")$p.value, error = function(e) NA_real_)
  lb2 = tryCatch(Box.test(res^2, lag = 20, type = "Ljung-Box")$p.value, error = function(e) NA_real_)
  arch = tryCatch(FinTS::ArchTest(res, lags = 12)$p.value, error = function(e) NA_real_)

  diag = ifelse(
    !is.na(lb2) && lb2 < 0.05,
    "Queda dependencia en residuos al cuadrado: revisar robustez",
    "Diagnóstico aceptable: no queda evidencia fuerte de ARCH residual"
  )

  data.frame(
    Muestra = muestra,
    Activo = limpiar_nombre_activo(activo),
    LjungBox_res_p20 = lb1,
    LjungBox_res2_p20 = lb2,
    ARCH_LM_p12 = arch,
    Diagnostico = diag,
    stringsAsFactors = FALSE
  )
}

estimar_gjr_muestra = function(prep, nombre_muestra) {
  fits = list()
  params = list()
  diags = list()
  vols = list()
  resids = list()
  sgarch_params = list()

  for (activo in prep$activos) {
    serie = prep$mat[, activo]

    cat("  - ", activo, ": GJR-GARCH\n", sep = "")
    fit = fit_ugarch_robusto(serie, activo, nombre_muestra)
    fits[[activo]] = fit
    params[[activo]] = extraer_parametros_gjr(fit, activo, nombre_muestra)
    diags[[activo]] = extraer_diagnosticos_gjr(fit, activo, nombre_muestra)

    vols[[activo]] = data.frame(
      Fecha = prep$fechas,
      Muestra = nombre_muestra,
      Activo = limpiar_nombre_activo(activo),
      Volatilidad_condicional = as.numeric(sigma(fit)),
      stringsAsFactors = FALSE
    )

    resids[[activo]] = data.frame(
      Fecha = prep$fechas,
      Muestra = nombre_muestra,
      Activo = limpiar_nombre_activo(activo),
      Residuo_estandarizado = as.numeric(residuals(fit, standardize = TRUE)),
      stringsAsFactors = FALSE
    )

    # Comparación informativa con sGARCH simétrico. No sustituye el modelo principal.
    fit_s = tryCatch(fit_sgarch_robusto(serie, activo, nombre_muestra), error = function(e) NULL)
    if (!is.null(fit_s)) {
      sgarch_params[[activo]] = extraer_parametros_sgarch(fit_s, activo, nombre_muestra)
    }
  }

  list(
    fits = fits,
    parametros = bind_rows(params) %>% mutate(across(where(is.numeric), ~ round(.x, 6))),
    diagnosticos = bind_rows(diags) %>% mutate(across(where(is.numeric), ~ round(.x, 6))),
    volatilidades = bind_rows(vols),
    residuos = bind_rows(resids),
    sgarch_comparativo = bind_rows(sgarch_params) %>% mutate(across(where(is.numeric), ~ round(.x, 6)))
  )
}

###########################################################################
# 6. DCC-GARCH
###########################################################################

crear_spec_dcc = function(k, usar_gjr = TRUE, distribution = "mvt", arma_order = c(1, 0)) {
  spec_uni = if (usar_gjr) {
    crear_spec_gjr(distribution = "std", arma_order = arma_order)
  } else {
    crear_spec_sgarch(distribution = "std", arma_order = arma_order)
  }

  uspec = rugarch::multispec(replicate(k, spec_uni))
  rmgarch::dccspec(
    uspec = uspec,
    dccOrder = c(1, 1),
    distribution = distribution
  )
}

control_solver_dcc = function(solver) {
  if (solver == "solnp") return(list(trace = 0, tol = 1e-7, delta = 1e-7, outer.iter = 200, inner.iter = 1500))
  if (solver == "nlminb") return(list(trace = 0, eval.max = 5000, iter.max = 5000, rel.tol = 1e-8))
  if (solver == "lbfgs") return(list(trace = 0, maxit = 5000))
  if (solver == "gosolnp") return(list(trace = 0, n.restarts = 5))
  list(trace = 0)
}

extraer_convergencia_dcc = function(fit) {
  conv = tryCatch(fit@mfit$convergence, error = function(e) NULL)
  if (is.null(conv) || length(conv) == 0) {
    conv = tryCatch(fit@mfit$fit$convergence, error = function(e) NULL)
  }
  escalar_num(conv, NA_real_)
}

fit_dcc_robusto = function(prep, nombre_muestra) {
  mat = prep$mat
  rownames(mat) = as.character(prep$fechas)

  # Orden conservador:
  # 1) se intenta primero GJR + t multivariante, que es el modelo principal.
  # 2) la ecuación de media sigue la referencia empírica: AR(1).
  # 3) si no hay convergencia limpia, se relaja a sGARCH y/o normal.
  intentos = expand.grid(
    usar_gjr = c(TRUE, FALSE),
    distribution = c("mvt", "mvnorm"),
    arma_codigo = c("10"),
    solver = c("solnp", "nlminb", "lbfgs"),
    stringsAsFactors = FALSE
  ) %>%
    mutate(
      prioridad_modelo = ifelse(usar_gjr, 1, 2),
      prioridad_dist = ifelse(distribution == "mvt", 1, 2),
      prioridad_arma = ifelse(arma_codigo == "10", 1, 2),
      prioridad_solver = match(solver, c("solnp", "nlminb", "lbfgs"))
    ) %>%
    arrange(prioridad_modelo, prioridad_dist, prioridad_arma, prioridad_solver)

  intentos_log = data.frame()
  mejor_fit = NULL
  mejor_score = Inf
  mejor_loglik = -Inf

  for (i in seq_len(nrow(intentos))) {
    usar_gjr = escalar_lgl(intentos$usar_gjr[i], TRUE)
    dist = escalar_chr(intentos$distribution[i], "mvt")
    arma_order = if (escalar_chr(intentos$arma_codigo[i], "10") == "10") c(1, 0) else c(0, 0)
    solv = escalar_chr(intentos$solver[i], "solnp")

    spec = crear_spec_dcc(k = ncol(mat), usar_gjr = usar_gjr, distribution = dist, arma_order = arma_order)

    n_warn_antes = nrow(warnings_log)
    error_msg = NA_character_

    cat("  - DCC intento: usar_gjr=", usar_gjr,
        ", dist=", dist,
        ", ", etiqueta_arma(arma_order),
        ", solver=", solv, "\n", sep = "")

    fit = tryCatch(
      ejecutar_con_warnings(
        rmgarch::dccfit(
          spec,
          data = mat,
          solver = solv,
          solver.control = control_solver_dcc(solv),
          fit.control = list(eval.se = FALSE)
        ),
        contexto = paste0("DCC ", nombre_muestra,
                          " | usar_gjr=", usar_gjr,
                          " | dist=", dist,
                          " | ", etiqueta_arma(arma_order),
                          " | solver=", solv),
        bloque = "DCC-GARCH"
      ),
      error = function(e) {
        error_msg <<- conditionMessage(e)
        NULL
      }
    )

    n_warn_despues = nrow(warnings_log)
    warn_intento = if (n_warn_despues > n_warn_antes) {
      paste(warnings_log$Mensaje[(n_warn_antes + 1):n_warn_despues], collapse = " | ")
    } else {
      ""
    }

    ajuste_valido = fit_dcc_tiene_correlaciones(fit, ncol(mat))

    conv = if (!is.null(fit)) extraer_convergencia_dcc(fit) else NA_real_

    loglik_raw = if (!is.null(fit)) {
      tryCatch(likelihood(fit), error = function(e) NA_real_)
    } else {
      NA_real_
    }
    loglik = escalar_num(loglik_raw, NA_real_)

    problema_conv_warning = escalar_lgl(
      grepl("convergence|convergen|optim gave code|failed to converge", warn_intento, ignore.case = TRUE),
      FALSE
    )

    score = dplyr::case_when(
      is.null(fit) ~ 99,
      !ajuste_valido ~ 98,
      !is.na(conv) && conv == 0 && !problema_conv_warning ~ 1,
      !is.na(conv) && conv == 0 ~ 2,
      is.na(conv) && !problema_conv_warning ~ 3,
      TRUE ~ 4
    )
    score = escalar_num(score, 99)

    estado = dplyr::case_when(
      is.null(fit) ~ "Error",
      !ajuste_valido ~ "Ajuste devuelto por el solver, pero sin correlaciones DCC válidas",
      score == 1 ~ "Convergencia limpia",
      score == 2 ~ "Convergencia numérica 0 con warning",
      score == 3 ~ "Ajuste sin código de convergencia ni warning crítico",
      TRUE ~ "Ajuste con posible problema de convergencia"
    )
    estado = escalar_chr(estado, "Estado no identificado")

    intentos_log = bind_rows(
      intentos_log,
      data.frame(
        Muestra = escalar_chr(nombre_muestra, "Muestra"),
        Intento = escalar_num(i, NA_real_),
        usar_gjr = escalar_lgl(usar_gjr, NA),
        Distribucion_DCC = escalar_chr(dist, NA_character_),
        Modelo_media_DCC = escalar_chr(etiqueta_arma(arma_order), NA_character_),
        Solver_DCC = escalar_chr(solv, NA_character_),
        Ajuste_valido = escalar_lgl(ajuste_valido, FALSE),
        Convergencia_DCC = escalar_num(conv, NA_real_),
        LogLik = escalar_num(loglik, NA_real_),
        Num_warnings_intento = escalar_num(n_warn_despues - n_warn_antes, 0),
        Warning_convergencia = escalar_lgl(problema_conv_warning, FALSE),
        Estado = escalar_chr(estado, NA_character_),
        Error = escalar_chr(error_msg, NA_character_),
        Warnings = escalar_chr(warn_intento, ""),
        stringsAsFactors = FALSE
      )
    )

    if (!is.null(fit) && ajuste_valido) {
      mejor_candidato = FALSE
      if (score < mejor_score) mejor_candidato = TRUE
      if (
        score == mejor_score &&
          is.finite(loglik) &&
          loglik > mejor_loglik
      ) {
        mejor_candidato = TRUE
      }

      if (mejor_candidato) {
        mejor_fit = fit
        mejor_score = score
        mejor_loglik = ifelse(is.na(loglik), -Inf, loglik)

        attr(mejor_fit, "usar_gjr_en_dcc") = usar_gjr
        attr(mejor_fit, "distribucion_dcc") = dist
        attr(mejor_fit, "arma_order_dcc") = etiqueta_arma(arma_order)
        attr(mejor_fit, "solver_dcc") = solv
        attr(mejor_fit, "convergencia_dcc") = conv
        attr(mejor_fit, "score_dcc") = score
      }

      if (score == 1 && !dcc_probar_todos_los_solvers) {
        attr(fit, "usar_gjr_en_dcc") = usar_gjr
        attr(fit, "distribucion_dcc") = dist
        attr(fit, "arma_order_dcc") = etiqueta_arma(arma_order)
        attr(fit, "solver_dcc") = solv
        attr(fit, "convergencia_dcc") = conv
        attr(fit, "score_dcc") = score
        attr(fit, "intentos_dcc") = intentos_log
        return(fit)
      }
    }
  }

  if (is.null(mejor_fit)) {
    stop(paste0("No se pudo estimar DCC-GARCH para ", nombre_muestra,
                ". Revisa la hoja de intentos DCC y warnings."))
  }

  if (mejor_score > 1) {
    registrar_warning(
      "DCC-GARCH",
      paste0(nombre_muestra, ": no se obtuvo un ajuste DCC completamente limpio. ",
             "Se conserva el mejor ajuste disponible y debe interpretarse con cautela."),
      contexto = nombre_muestra
    )
  }

  attr(mejor_fit, "intentos_dcc") = intentos_log
  mejor_fit
}

extraer_parametros_dcc = function(fit, muestra) {
  co = tryCatch(coef(fit), error = function(e) numeric(0))
  matcoef = tryCatch(fit@mfit$matcoef, error = function(e) NULL)

  if (length(co) == 0) {
    return(data.frame(Muestra = muestra, Parametro = character(0), Estimacion = numeric(0)))
  }

  out = data.frame(
    Muestra = muestra,
    Parametro = names(co),
    Estimacion = as.numeric(co),
    stringsAsFactors = FALSE
  )

  if (!is.null(matcoef)) {
    matdf = data.frame(
      Parametro = rownames(matcoef),
      Error_std = matcoef[, 2],
      t_value = matcoef[, 3],
      p_value = matcoef[, 4],
      stringsAsFactors = FALSE
    )
    out = left_join(out, matdf, by = "Parametro")
  }

  out %>%
    mutate(
      Usa_GJR_univariante = attr(fit, "usar_gjr_en_dcc"),
      Distribucion_DCC = attr(fit, "distribucion_dcc"),
      Modelo_media_DCC = attr(fit, "arma_order_dcc"),
      Solver_DCC = attr(fit, "solver_dcc"),
      Convergencia_DCC = attr(fit, "convergencia_dcc"),
      Score_DCC = attr(fit, "score_dcc")
    ) %>%
    mutate(across(where(is.numeric), ~ round(.x, 6)))
}

extraer_correlaciones_dcc = function(fit, prep, muestra) {
  arr = rmgarch::rcor(fit)
  activos = dimnames(arr)[[1]]
  if (is.null(activos)) activos = prep$activos
  pares = t(combn(activos, 2))

  salida = lapply(seq_len(nrow(pares)), function(i) {
    a1 = pares[i, 1]
    a2 = pares[i, 2]
    data.frame(
      Fecha = prep$fechas,
      Muestra = muestra,
      Activo_1 = limpiar_nombre_activo(a1),
      Activo_2 = limpiar_nombre_activo(a2),
      Par = paste(limpiar_nombre_activo(a1), limpiar_nombre_activo(a2), sep = " - "),
      Correlacion_DCC = as.numeric(arr[a1, a2, ]),
      stringsAsFactors = FALSE
    )
  })

  bind_rows(salida)
}

resumir_correlaciones_dcc = function(corr, subperiodos = NULL) {
  base = corr
  if (!is.null(subperiodos)) {
    mapa_sub = data.frame(Fecha = unique(corr$Fecha), Subperiodo = subperiodos[seq_along(unique(corr$Fecha))])
    base = corr %>% left_join(mapa_sub, by = "Fecha")
  } else {
    base$Subperiodo = "Muestra completa"
  }

  base %>%
    group_by(Muestra, Subperiodo, Par) %>%
    summarise(
      Media = mean(Correlacion_DCC, na.rm = TRUE),
      Mediana = median(Correlacion_DCC, na.rm = TRUE),
      Minimo = min(Correlacion_DCC, na.rm = TRUE),
      Maximo = max(Correlacion_DCC, na.rm = TRUE),
      Desv_tipica = sd(Correlacion_DCC, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(across(where(is.numeric), ~ round(.x, 6)))
}

###########################################################################
# 7. DIEBOLD-YILMAZ / CONNECTEDNESS
###########################################################################

objeto_a_df = function(x, fechas_ref = NULL, nombre_valor = "Valor") {
  if (is.null(x)) return(NULL)

  if (zoo::is.zoo(x)) {
    fechas = as.Date(zoo::index(x))
    core = zoo::coredata(x)
  } else {
    core = x
    fechas = NULL
  }

  if (is.vector(core) && !is.list(core)) {
    n = length(core)
    if (is.null(fechas)) fechas = if (!is.null(fechas_ref)) tail(fechas_ref, n) else seq_len(n)
    out = data.frame(Fecha = fechas, stringsAsFactors = FALSE)
    out[[nombre_valor]] = as.numeric(core)
    return(out)
  }

  if (is.matrix(core) || is.data.frame(core)) {
    df = as.data.frame(core)
    if (!is.null(fechas)) {
      df$Fecha = fechas
    } else if (!is.null(fechas_ref) && nrow(df) <= length(fechas_ref)) {
      df$Fecha = tail(fechas_ref, nrow(df))
    } else {
      df$Fecha = seq_len(nrow(df))
    }
    df = df %>% relocate(Fecha)
    return(df)
  }

  NULL
}

objeto_a_largo = function(x, fechas_ref = NULL, nombre_valor = "Valor") {
  df = objeto_a_df(x, fechas_ref, nombre_valor)
  if (is.null(df)) return(NULL)
  if (ncol(df) == 2 && names(df)[2] == nombre_valor) return(df)
  df %>%
    pivot_longer(cols = -Fecha, names_to = "Activo", values_to = nombre_valor) %>%
    mutate(Activo = limpiar_nombre_activo(Activo))
}

extraer_tabla_ca = function(ca, muestra, tipo_datos, bloque) {
  tab = tryCatch(ca$TABLE, error = function(e) NULL)
  if (is.null(tab)) return(NULL)
  df = as.data.frame(tab)
  df = tibble::rownames_to_column(df, var = "Indicador")
  df = df %>%
    mutate(Muestra = muestra, Tipo_datos = tipo_datos, Bloque = bloque) %>%
    relocate(Muestra, Tipo_datos, Bloque)
  df
}

extraer_net_vector = function(ca) {
  net = tryCatch(ca$NET, error = function(e) NULL)

  if (!is.null(net)) {
    if (zoo::is.zoo(net)) net = zoo::coredata(net)
    if (is.matrix(net) || is.data.frame(net)) {
      x = colMeans(as.matrix(net), na.rm = TRUE)
      return(x)
    }
    if (is.vector(net) && !is.list(net)) return(net)
  }

  tab = tryCatch(ca$TABLE, error = function(e) NULL)
  if (!is.null(tab)) {
    m = as.matrix(tab)
    rn = rownames(m)
    if (!is.null(rn) && any(toupper(rn) == "NET")) {
      fila = m[which(toupper(rn) == "NET")[1], ]
      fila = suppressWarnings(as.numeric(fila))
      names(fila) = colnames(m)
      fila = fila[!is.na(fila)]
      return(fila)
    }
  }

  NULL
}

extraer_tci_valor = function(ca) {
  tci = tryCatch(ca$TCI, error = function(e) NULL)
  if (is.null(tci)) return(NA_real_)
  if (zoo::is.zoo(tci)) tci = zoo::coredata(tci)
  tci = suppressWarnings(as.numeric(tci))
  if (length(tci) == 0 || all(is.na(tci))) return(NA_real_)
  mean(tci, na.rm = TRUE)
}

calcular_connectedness = function(mat, fechas, muestra, tipo_datos,
                                  bloque = "Muestra completa",
                                  dinamico = FALSE,
                                  nlag = nlag_dy,
                                  nfore = nfore_dy,
                                  window_size = NULL) {
  if (nrow(mat) < (nlag + nfore + 30)) {
    registrar_warning(
      "Connectedness",
      paste0("No se calcula connectedness para ", muestra, " - ", bloque, ": pocas observaciones."),
      contexto = paste(muestra, tipo_datos, bloque)
    )
    return(NULL)
  }

  x = zoo::zoo(mat, order.by = fechas)

  ws = if (dinamico) window_size else NULL
  if (dinamico && is.null(ws)) {
    ws = min(window_dy_preferida, floor(nrow(mat) * 0.35))
    ws = max(ws, 100)
  }
  if (dinamico && ws >= nrow(mat)) ws = floor(nrow(mat) * 0.60)
  if (dinamico && ws < 80) {
    registrar_warning("Connectedness", paste0("Ventana dinámica demasiado pequeña para ", muestra, " - ", bloque), muestra)
    return(NULL)
  }

  ca = tryCatch(
    ejecutar_con_warnings(
      ConnectednessApproach::ConnectednessApproach(
        x,
        nlag = nlag,
        nfore = nfore,
        window.size = ws,
        model = "VAR",
        connectedness = "Time"
      ),
      contexto = paste0("Connectedness ", muestra, " - ", tipo_datos, " - ", bloque, " - dinamico=", dinamico),
      bloque = "Connectedness"
    ),
    error = function(e) {
      registrar_warning(
        "Connectedness",
        paste0("Error ConnectednessApproach en ", muestra, " - ", bloque, " - ", tipo_datos, ": ", e$message),
        contexto = paste(muestra, tipo_datos, bloque)
      )
      NULL
    }
  )

  if (is.null(ca)) return(NULL)

  net = extraer_net_vector(ca)
  transmisor = if (!is.null(net) && length(net) > 0) names(which.max(net)) else NA_character_
  receptor = if (!is.null(net) && length(net) > 0) names(which.min(net)) else NA_character_

  resumen = data.frame(
    Muestra = muestra,
    Tipo_datos = tipo_datos,
    Bloque = bloque,
    Dinamico = dinamico,
    Observaciones = nrow(mat),
    Activos = paste(limpiar_nombre_activo(colnames(mat)), collapse = ", "),
    nlag = nlag,
    nfore = nfore,
    window_size = ifelse(is.null(ws), NA, ws),
    TCI_medio = extraer_tci_valor(ca),
    Principal_transmisor_neto = limpiar_nombre_activo(transmisor),
    Principal_receptor_neto = limpiar_nombre_activo(receptor),
    stringsAsFactors = FALSE
  )

  tabla = extraer_tabla_ca(ca, muestra, tipo_datos, bloque)

  tci_df = objeto_a_df(tryCatch(ca$TCI, error = function(e) NULL), fechas, "TCI")
  if (!is.null(tci_df)) {
    tci_df = tci_df %>%
      mutate(Muestra = muestra, Tipo_datos = tipo_datos, Bloque = bloque) %>%
      relocate(Muestra, Tipo_datos, Bloque)
  }

  net_df = objeto_a_largo(tryCatch(ca$NET, error = function(e) NULL), fechas, "NET")
  if (!is.null(net_df)) {
    net_df = net_df %>%
      mutate(Muestra = muestra, Tipo_datos = tipo_datos, Bloque = bloque) %>%
      relocate(Muestra, Tipo_datos, Bloque)
  }

  to_df = objeto_a_largo(tryCatch(ca$TO, error = function(e) NULL), fechas, "TO")
  if (!is.null(to_df)) {
    to_df = to_df %>%
      mutate(Muestra = muestra, Tipo_datos = tipo_datos, Bloque = bloque) %>%
      relocate(Muestra, Tipo_datos, Bloque)
  }

  from_df = objeto_a_largo(tryCatch(ca$FROM, error = function(e) NULL), fechas, "FROM")
  if (!is.null(from_df)) {
    from_df = from_df %>%
      mutate(Muestra = muestra, Tipo_datos = tipo_datos, Bloque = bloque) %>%
      relocate(Muestra, Tipo_datos, Bloque)
  }

  list(
    ca = ca,
    resumen = resumen %>% mutate(across(where(is.numeric), ~ round(.x, 6))),
    tabla = tabla,
    tci = tci_df,
    net = net_df,
    to = to_df,
    from = from_df
  )
}

calcular_connectedness_subperiodos = function(mat, fechas, subperiodo, muestra, tipo_datos) {
  subperiodos = unique(subperiodo)
  subperiodos = subperiodos[!is.na(subperiodos)]
  resultados = list()

  for (sp in subperiodos) {
    idx = which(subperiodo == sp)
    if (length(idx) < min_obs_subperiodo) {
      registrar_warning(
        "Subperiodos",
        paste0("Se omite subperiodo '", sp, "' en ", muestra,
               " por tener solo ", length(idx), " observaciones."),
        contexto = paste(muestra, tipo_datos, sp)
      )
      next
    }

    resultados[[sp]] = calcular_connectedness(
      mat = mat[idx, , drop = FALSE],
      fechas = fechas[idx],
      muestra = muestra,
      tipo_datos = tipo_datos,
      bloque = sp,
      dinamico = FALSE
    )
  }

  resultados
}

###########################################################################
# 8. LECTURA DE INSUMOS
###########################################################################

retornos_m1 = leer_retornos(archivo_ret_m1, "Muestra 1")
retornos_m2 = leer_retornos(archivo_ret_m2, "Muestra 2")

prep_m1 = preparar_matriz_retornos(retornos_m1, "Muestra 1")
prep_m2 = preparar_matriz_retornos(retornos_m2, "Muestra 2")

validacion_insumos = data.frame(
  Muestra = c("Muestra 1", "Muestra 2"),
  Archivo = c(archivo_ret_m1, archivo_ret_m2),
  Fecha_inicio = c(min(prep_m1$fechas), min(prep_m2$fechas)),
  Fecha_fin = c(max(prep_m1$fechas), max(prep_m2$fechas)),
  Observaciones = c(prep_m1$n, prep_m2$n),
  Num_activos = c(prep_m1$k, prep_m2$k),
  Mediana_abs_retorno_original = c(prep_m1$mediana_abs_retorno, prep_m2$mediana_abs_retorno),
  Escala_aplicada = c(prep_m1$escala_aplicada, prep_m2$escala_aplicada),
  Activos = c(
    paste(limpiar_nombre_activo(prep_m1$activos), collapse = ", "),
    paste(limpiar_nombre_activo(prep_m2$activos), collapse = ", ")
  ),
  stringsAsFactors = FALSE
)

###########################################################################
# 9. ESTIMACIÓN GJR-GARCH
###########################################################################

cat("\nEstimando GJR-GARCH para Muestra 1...\n")
gjr_m1 = estimar_gjr_muestra(prep_m1, "Muestra 1")

cat("\nEstimando GJR-GARCH para Muestra 2...\n")
gjr_m2 = estimar_gjr_muestra(prep_m2, "Muestra 2")

parametros_gjr = bind_rows(gjr_m1$parametros, gjr_m2$parametros)
diagnosticos_gjr = bind_rows(gjr_m1$diagnosticos, gjr_m2$diagnosticos)
volatilidades_gjr = bind_rows(gjr_m1$volatilidades, gjr_m2$volatilidades)
residuos_gjr = bind_rows(gjr_m1$residuos, gjr_m2$residuos)

sgarch_comparativo = bind_rows(gjr_m1$sgarch_comparativo, gjr_m2$sgarch_comparativo)
gjr_vs_sgarch = parametros_gjr %>%
  select(Muestra, Activo, Modelo_media, Distribucion, AIC_GJR = AIC, BIC_GJR = BIC,
         gamma1, p_gamma1, sig_gamma1, Interpretacion_gamma_TFM) %>%
  left_join(
    sgarch_comparativo %>% select(Muestra, Activo, AIC_sGARCH = AIC, BIC_sGARCH = BIC),
    by = c("Muestra", "Activo")
  ) %>%
  mutate(
    Delta_AIC_sGARCH_menos_GJR = AIC_sGARCH - AIC_GJR,
    Delta_BIC_sGARCH_menos_GJR = BIC_sGARCH - BIC_GJR,
    Lectura = case_when(
      is.na(Delta_AIC_sGARCH_menos_GJR) ~ "No evaluable",
      Delta_AIC_sGARCH_menos_GJR > 0 & p_gamma1 < 0.05 ~ "GJR mejora y gamma es significativo",
      Delta_AIC_sGARCH_menos_GJR > 0 & p_gamma1 >= 0.05 ~ "GJR mejora levemente/por ajuste, pero gamma no es significativo",
      Delta_AIC_sGARCH_menos_GJR <= 0 & p_gamma1 >= 0.05 ~ "El modelo simétrico no queda peor y gamma no es significativo",
      TRUE ~ "Revisar conjuntamente AIC/BIC y gamma"
    )
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 6)))

crear_matriz_vol = function(vols, muestra) {
  vols %>%
    filter(Muestra == muestra) %>%
    select(Fecha, Activo, Volatilidad_condicional) %>%
    pivot_wider(names_from = Activo, values_from = Volatilidad_condicional) %>%
    arrange(Fecha)
}

vol_m1_wide = crear_matriz_vol(volatilidades_gjr, "Muestra 1")
vol_m2_wide = crear_matriz_vol(volatilidades_gjr, "Muestra 2")

mat_vol_m1 = as.matrix(vol_m1_wide[, -1, drop = FALSE])
mat_vol_m2 = as.matrix(vol_m2_wide[, -1, drop = FALSE])
fechas_vol_m1 = vol_m1_wide$Fecha
fechas_vol_m2 = vol_m2_wide$Fecha

###########################################################################
# 10. ESTIMACIÓN DCC-GARCH
###########################################################################

cat("\nEstimando DCC-GARCH para Muestra 1...\n")
dcc_m1 = fit_dcc_robusto(prep_m1, "Muestra 1")

cat("\nEstimando DCC-GARCH para Muestra 2...\n")
dcc_m2 = fit_dcc_robusto(prep_m2, "Muestra 2")

dcc_intentos = bind_rows(
  attr(dcc_m1, "intentos_dcc"),
  attr(dcc_m2, "intentos_dcc")
)

parametros_dcc = bind_rows(
  extraer_parametros_dcc(dcc_m1, "Muestra 1"),
  extraer_parametros_dcc(dcc_m2, "Muestra 2")
)

corr_dcc_m1 = extraer_correlaciones_dcc(dcc_m1, prep_m1, "Muestra 1")
corr_dcc_m2 = extraer_correlaciones_dcc(dcc_m2, prep_m2, "Muestra 2")
corr_dcc = bind_rows(corr_dcc_m1, corr_dcc_m2)

resumen_corr_dcc_m1 = resumir_correlaciones_dcc(corr_dcc_m1, prep_m1$subperiodo)
resumen_corr_dcc_m2 = resumir_correlaciones_dcc(corr_dcc_m2, prep_m2$subperiodo)
resumen_corr_dcc = bind_rows(resumen_corr_dcc_m1, resumen_corr_dcc_m2)

###########################################################################
# 11. CONNECTEDNESS
###########################################################################

cat("\nCalculando connectedness estática sobre retornos...\n")
dy_ret_m1 = calcular_connectedness(prep_m1$mat, prep_m1$fechas, "Muestra 1", "Retornos", "Muestra completa", dinamico = FALSE)
dy_ret_m2 = calcular_connectedness(prep_m2$mat, prep_m2$fechas, "Muestra 2", "Retornos", "Muestra completa", dinamico = FALSE)

cat("\nCalculando connectedness estática sobre volatilidades condicionales...\n")
dy_vol_m1 = calcular_connectedness(mat_vol_m1, fechas_vol_m1, "Muestra 1", "Volatilidad GJR-GARCH", "Muestra completa", dinamico = FALSE)
dy_vol_m2 = calcular_connectedness(mat_vol_m2, fechas_vol_m2, "Muestra 2", "Volatilidad GJR-GARCH", "Muestra completa", dinamico = FALSE)

cat("\nCalculando connectedness por subperiodos sobre retornos...\n")
dy_ret_sub_m1 = calcular_connectedness_subperiodos(prep_m1$mat, prep_m1$fechas, prep_m1$subperiodo, "Muestra 1", "Retornos")
dy_ret_sub_m2 = calcular_connectedness_subperiodos(prep_m2$mat, prep_m2$fechas, prep_m2$subperiodo, "Muestra 2", "Retornos")

cat("\nCalculando connectedness por subperiodos sobre volatilidades...\n")
sub_vol_m1 = prep_m1$subperiodo[match(fechas_vol_m1, prep_m1$fechas)]
sub_vol_m2 = prep_m2$subperiodo[match(fechas_vol_m2, prep_m2$fechas)]
dy_vol_sub_m1 = calcular_connectedness_subperiodos(mat_vol_m1, fechas_vol_m1, sub_vol_m1, "Muestra 1", "Volatilidad GJR-GARCH")
dy_vol_sub_m2 = calcular_connectedness_subperiodos(mat_vol_m2, fechas_vol_m2, sub_vol_m2, "Muestra 2", "Volatilidad GJR-GARCH")

cat("\nCalculando connectedness dinámica sobre retornos...\n")
dy_ret_dyn_m1 = calcular_connectedness(prep_m1$mat, prep_m1$fechas, "Muestra 1", "Retornos", "Dinámica rolling", dinamico = TRUE)
dy_ret_dyn_m2 = calcular_connectedness(prep_m2$mat, prep_m2$fechas, "Muestra 2", "Retornos", "Dinámica rolling", dinamico = TRUE)

cat("\nCalculando connectedness dinámica sobre volatilidades...\n")
dy_vol_dyn_m1 = calcular_connectedness(mat_vol_m1, fechas_vol_m1, "Muestra 1", "Volatilidad GJR-GARCH", "Dinámica rolling", dinamico = TRUE)
dy_vol_dyn_m2 = calcular_connectedness(mat_vol_m2, fechas_vol_m2, "Muestra 2", "Volatilidad GJR-GARCH", "Dinámica rolling", dinamico = TRUE)

lista_dy_principales = list(
  dy_ret_m1, dy_ret_m2, dy_vol_m1, dy_vol_m2,
  dy_ret_dyn_m1, dy_ret_dyn_m2, dy_vol_dyn_m1, dy_vol_dyn_m2
)

extraer_componente_dy = function(x, componente) {
  if (is.null(x)) return(NULL)
  if (is.data.frame(x)) return(NULL)
  if (!is.list(x)) return(NULL)
  nms = names(x)
  if (is.null(nms) || !(componente %in% nms)) return(NULL)
  x[[componente]]
}

resumen_connectedness = bind_rows(
  lapply(lista_dy_principales, extraer_componente_dy, componente = "resumen")
)

lista_dy_subperiodos = c(
  unname(dy_ret_sub_m1),
  unname(dy_ret_sub_m2),
  unname(dy_vol_sub_m1),
  unname(dy_vol_sub_m2)
)

resumen_subperiodos = bind_rows(
  lapply(lista_dy_subperiodos, extraer_componente_dy, componente = "resumen")
)

extraer_tci_total = function(...) {
  xs = list(...)
  bind_rows(lapply(xs, extraer_componente_dy, componente = "tci"))
}

extraer_net_total = function(...) {
  xs = list(...)
  bind_rows(lapply(xs, extraer_componente_dy, componente = "net"))
}

tci_dinamico = extraer_tci_total(dy_ret_dyn_m1, dy_ret_dyn_m2, dy_vol_dyn_m1, dy_vol_dyn_m2)
net_dinamico = extraer_net_total(dy_ret_dyn_m1, dy_ret_dyn_m2, dy_vol_dyn_m1, dy_vol_dyn_m2)

###########################################################################
# 12. GRÁFICOS EDITORIALES - v17 BLANCOS, AMPLIOS Y AJUSTADOS
###########################################################################

rutas_graficos = data.frame(
  Grafico = character(0),
  Archivo_PNG = character(0),
  Archivo_TIFF = character(0),
  Archivo_PDF = character(0),
  Archivo_SVG = character(0),
  DPI = numeric(0),
  Pixeles_PNG_TIFF = character(0),
  stringsAsFactors = FALSE
)

anotar_ruta = function(nombre_grafico, ruta_df) {
  bind_rows(
    rutas_graficos,
    data.frame(
      Grafico = nombre_grafico,
      Archivo_PNG = ruta_df$Archivo_PNG,
      Archivo_TIFF = if ("Archivo_TIFF" %in% names(ruta_df)) ruta_df$Archivo_TIFF else NA_character_,
      Archivo_PDF = ruta_df$Archivo_PDF,
      Archivo_SVG = if ("Archivo_SVG" %in% names(ruta_df)) ruta_df$Archivo_SVG else NA_character_,
      DPI = if ("DPI" %in% names(ruta_df)) ruta_df$DPI else NA_real_,
      Pixeles_PNG_TIFF = if ("Pixeles_PNG_TIFF" %in% names(ruta_df)) ruta_df$Pixeles_PNG_TIFF else NA_character_,
      stringsAsFactors = FALSE
    )
  )
}

pal_pares = setNames(pal_pares_base[seq_along(sort(unique(corr_dcc$Par)))], sort(unique(corr_dcc$Par)))

# 12.1 Volatilidades condicionales GJR-GARCH.
# Muestra 2 se divide en dos figuras para que los paneles sean legibles
# al insertarlos en Word o imprimirlos. Muestra 1 se mantiene en una sola
# figura porque solo contiene tres activos.
crear_grafico_vol = function(muestra_obj, activos_sel = NULL, titulo_extra = NULL) {
  df = volatilidades_gjr %>%
    filter(Muestra == muestra_obj)

  if (!is.null(activos_sel)) {
    df = df %>% filter(Activo %in% activos_sel)
  }

  if (nrow(df) == 0) return(NULL)

  niveles_activos = names(pal_activos)[names(pal_activos) %in% unique(df$Activo)]

  df = df %>%
    mutate(
      Fecha = as.Date(Fecha),
      Activo = factor(Activo, levels = niveles_activos)
    )

  rg = rango_fecha_datos(df)

  titulo = paste0("Volatilidad condicional GJR-GARCH(1,1) · ", muestra_obj)
  if (!is.null(titulo_extra)) titulo = paste0(titulo, " · ", titulo_extra)

  g = ggplot(df, aes(x = Fecha, y = Volatilidad_condicional, color = Activo)) +
    geom_line(linewidth = 0.58, alpha = 0.96) +
    facet_wrap(~ Activo, scales = "free_y", ncol = 1) +
    scale_color_manual(values = pal_activos, drop = FALSE) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.24))) +
    escala_fecha_tfm(limits = rg) +
    labs(
      x = NULL,
      y = "Sigma condicional"
    ) +
    theme_tfm()

  g = anadir_bandas_eventos(g, rg[1], rg[2], etiquetas = FALSE)
  g = anadir_etiquetas_bandas(g, df, "Volatilidad_condicional", facet_var = "Activo", fecha_min = rg[1], fecha_max = rg[2])
  g
}

g_vol_m1 = crear_grafico_vol("Muestra 1")

if (!is.null(g_vol_m1)) {
  rutas_graficos = anotar_ruta(
    "Volatilidades GJR Muestra 1",
    guardar_grafico(g_vol_m1, "01_volatilidades_gjr_Muestra_1_final.png", ancho = 18.2, alto = 11.2)
  )
}

# Muestra 2 en dos bloques: evita paneles demasiado estrechos y mejora lectura.
bloques_vol_m2 = list(
  "bloque 1" = c("WTI", "S&P 500"),
  "bloque 2" = c("Oro", "Bitcoin")
)

for (bb in seq_along(bloques_vol_m2)) {
  nombre_bloque = names(bloques_vol_m2)[bb]
  activos_bb = bloques_vol_m2[[bb]]

  g_vol_bb = crear_grafico_vol(
    "Muestra 2",
    activos_sel = activos_bb,
    titulo_extra = nombre_bloque
  )

  if (!is.null(g_vol_bb)) {
    rutas_graficos = anotar_ruta(
      paste0("Volatilidades GJR Muestra 2 ", nombre_bloque),
      guardar_grafico(
        g_vol_bb,
        paste0("01_volatilidades_gjr_Muestra_2_bloque_", bb, "_final.png"),
        ancho = 18.2,
        alto = 8.5
      )
    )
  }
}

# 12.2 Correlaciones DCC-GARCH.
# En Muestra 2 se generan además bloques de dos pares para insertar en Word
# con mayor legibilidad. Las correlaciones se muestran en escala teórica [-1, 1].
orden_pares_preferido = c(
  "Oro - Bitcoin",
  "S&P 500 - Bitcoin",
  "S&P 500 - Oro",
  "WTI - Bitcoin",
  "WTI - Oro",
  "WTI - S&P 500"
)

ordenar_pares_dcc = function(pares) {
  pares = unique(as.character(pares))
  c(orden_pares_preferido[orden_pares_preferido %in% pares],
    sort(setdiff(pares, orden_pares_preferido)))
}

crear_grafico_corr = function(corr_df, muestra_obj, pares_sel = NULL, titulo_extra = NULL) {
  pares_orden = ordenar_pares_dcc(unique(corr_df$Par))
  if (!is.null(pares_sel)) pares_orden = pares_orden[pares_orden %in% pares_sel]

  df = corr_df %>%
    filter(Par %in% pares_orden) %>%
    mutate(
      Fecha = as.Date(Fecha),
      Par = factor(Par, levels = pares_orden)
    )

  if (nrow(df) == 0) return(NULL)

  # La correlación DCC por definición pertenece a [-1, 1].
  # Se mantiene la escala completa para evitar interpretaciones engañosas.
  lim_y = 1
  # Rango exacto de los datos del gráfico: elimina huecos iniciales/finales innecesarios.
  rg = rango_fecha_datos(df)

  titulo = paste0("Correlaciones condicionales dinámicas DCC-GARCH · ", muestra_obj)
  if (!is.null(titulo_extra)) titulo = paste0(titulo, " · ", titulo_extra)

  g = ggplot(df, aes(x = Fecha, y = Correlacion_DCC, color = Par)) +
    geom_hline(yintercept = 0, linewidth = 0.55, color = color_cero) +
    geom_line(linewidth = 0.72, alpha = 0.98) +
    facet_wrap(~ Par, scales = "fixed", ncol = 1) +
    scale_color_manual(values = pal_pares, drop = FALSE) +
    scale_y_continuous(limits = c(-1, 1.35), breaks = c(-1, -0.5, 0, 0.5, 1),
                       labels = scales::label_number(accuracy = 0.1)) +
    escala_fecha_tfm(limits = rg) +
    labs(
      x = NULL,
      y = "Correlación DCC"
    ) +
    theme_tfm() +
    theme(
      legend.position = "bottom",
      panel.spacing = grid::unit(1.55, "lines")
    )

  g = anadir_bandas_eventos(g, rg[1], rg[2], etiquetas = FALSE)
  g = anadir_etiquetas_bandas(g, df, "Correlacion_DCC", facet_var = "Par", fecha_min = rg[1], fecha_max = rg[2])
  g
}

g_corr_m1 = crear_grafico_corr(corr_dcc_m1, "Muestra 1")
if (!is.null(g_corr_m1)) {
  rutas_graficos = anotar_ruta(
    "Correlaciones DCC Muestra 1",
    guardar_grafico(g_corr_m1, "02_correlaciones_dcc_Muestra_1_final.png", ancho = 19.0, alto = 12.2)
  )
}

# Muestra 2: bloques de dos pares para que se lean bien en Word/impresión.
pares_m2 = ordenar_pares_dcc(unique(corr_dcc_m2$Par))
bloques_m2 = split(pares_m2, ceiling(seq_along(pares_m2) / 2))

for (bb in seq_along(bloques_m2)) {
  pares_bb = bloques_m2[[bb]]
  g_bb = crear_grafico_corr(
    corr_dcc_m2,
    "Muestra 2",
    pares_sel = pares_bb,
    titulo_extra = paste0("bloque ", bb)
  )
  if (!is.null(g_bb)) {
    rutas_graficos = anotar_ruta(
      paste0("Correlaciones DCC Muestra 2 bloque ", bb),
      guardar_grafico(
        g_bb,
        paste0("02_correlaciones_dcc_Muestra_2_bloque_", bb, "_final.png"),
        ancho = 18.5,
        alto = 8.0
      )
    )
  }
}

# También se conserva una versión panorámica completa, por si se necesita en anexo.
g_corr_m2_full = crear_grafico_corr(corr_dcc_m2, "Muestra 2", titulo_extra = "vista completa")
if (!is.null(g_corr_m2_full)) {
  rutas_graficos = anotar_ruta(
    "Correlaciones DCC Muestra 2 completa",
    guardar_grafico(g_corr_m2_full, "02_correlaciones_dcc_Muestra_2_completa_final.png", ancho = 19.0, alto = 16.6)
  )
}

# 12.3 TCI dinámico comparado y por muestra.
if (!is.null(tci_dinamico) && nrow(tci_dinamico) > 0) {
  tci_plot = tci_dinamico %>%
    mutate(
      Fecha = as.Date(Fecha),
      Tipo_datos = factor(Tipo_datos, levels = names(pal_tipo))
    )

  # Figura comparada con el mismo eje temporal en ambas muestras.
  # Así los años coinciden verticalmente entre paneles; la línea de Muestra 2
  # comienza más tarde porque esa muestra tiene fecha inicial posterior.
  rg_tci_global = rango_fecha_datos(tci_plot)

  g_tci = ggplot(tci_plot, aes(x = Fecha, y = TCI, color = Tipo_datos)) +
    geom_line(linewidth = 0.86, alpha = 0.98) +
    facet_wrap(~ Muestra, ncol = 1, scales = "fixed") +
    scale_color_manual(values = pal_tipo, drop = FALSE) +
    scale_y_continuous(limits = c(0, NA), labels = scales::label_number(accuracy = 1), expand = expansion(mult = c(0.03, 0.16))) +
    escala_fecha_tfm(limits = rg_tci_global) +
    labs(
      x = NULL,
      y = "TCI"
    ) +
    theme_tfm()

  g_tci = anadir_bandas_eventos_por_muestra(g_tci, tci_plot, etiquetas = FALSE)
  g_tci = anadir_etiquetas_bandas_por_muestra(g_tci, tci_plot, "TCI")
  rutas_graficos = anotar_ruta("TCI dinámico comparado", guardar_grafico(g_tci, "05_TCI_dinamico_comparado_final.png", ancho = 18.7, alto = 9.8))

  for (mm in unique(tci_plot$Muestra)) {
    df_mm = tci_plot %>% filter(Muestra == mm)

    rg = rango_fecha_datos(df_mm)

    g_mm = ggplot(df_mm, aes(x = Fecha, y = TCI, color = Tipo_datos)) +
      geom_line(linewidth = 0.92, alpha = 0.98) +
      scale_color_manual(values = pal_tipo, drop = FALSE) +
      scale_y_continuous(limits = c(0, NA), labels = scales::label_number(accuracy = 1), expand = expansion(mult = c(0.03, 0.16))) +
      escala_fecha_tfm(limits = rg) +
      labs(
        x = NULL,
        y = "TCI"
      ) +
      theme_tfm()

    g_mm = anadir_bandas_eventos(g_mm, rg[1], rg[2], etiquetas = FALSE)
    g_mm = anadir_etiquetas_bandas(g_mm, df_mm, "TCI", fecha_min = rg[1], fecha_max = rg[2])

    rutas_graficos = anotar_ruta(
      paste0("TCI dinámico ", mm),
      guardar_grafico(g_mm, paste0("05_TCI_dinamico_", nombre_corto(mm), "_final.png"), ancho = 18.5, alto = 8.4)
    )
  }
}

# 12.4 NET spillovers dinámicos.
# Se mantiene relleno positivo/negativo, y se añaden bandas de los tres episodios
# principales porque aquí sí ayudan a interpretar cambios de rol neto.
crear_grafico_net_separado = function(datos_net, muestra_obj, tipo_obj) {
  df = datos_net %>%
    filter(Muestra == muestra_obj, Tipo_datos == tipo_obj) %>%
    mutate(
      Fecha = as.Date(Fecha),
      Activo = factor(Activo, levels = names(pal_activos)[names(pal_activos) %in% unique(Activo)]),
      Rol = ifelse(NET >= 0, "Transmisor neto", "Receptor neto")
    )

  if (nrow(df) == 0) return(NULL)

  rg = rango_fecha_datos(df)

  g = ggplot(df, aes(x = Fecha, y = NET)) +
    geom_hline(yintercept = 0, linewidth = 0.58, color = color_cero) +
    geom_ribbon(aes(ymin = pmin(NET, 0), ymax = 0), fill = "#C85C46", alpha = 0.34) +
    geom_ribbon(aes(ymin = 0, ymax = pmax(NET, 0)), fill = "#3E8A67", alpha = 0.34) +
    geom_line(color = "#1F252B", linewidth = 0.42, alpha = 0.92) +
    facet_wrap(~ Activo, scales = "free_y", ncol = 1) +
    escala_fecha_tfm(limits = rg) +
    labs(
      x = NULL,
      y = "NET spillover"
    ) +
    theme_tfm()

  g = anadir_bandas_eventos(g, rg[1], rg[2], etiquetas = FALSE)
  g = anadir_etiquetas_bandas(g, df, "NET", facet_var = "Activo", fecha_min = rg[1], fecha_max = rg[2])
  g
}

if (!is.null(net_dinamico) && nrow(net_dinamico) > 0) {
  combos_net = net_dinamico %>% distinct(Muestra, Tipo_datos)
  for (ii in seq_len(nrow(combos_net))) {
    mm = combos_net$Muestra[ii]
    tt = combos_net$Tipo_datos[ii]
    g_tmp = crear_grafico_net_separado(net_dinamico, mm, tt)
    if (!is.null(g_tmp)) {
      archivo_tmp = paste0("06_NET_spillovers_", nombre_corto(mm), "_", nombre_corto(tt), "_final.png")
      alto_tmp = ifelse(mm == "Muestra 2", 14.0, 11.6)
      rutas_graficos = anotar_ruta(
        paste("NET dinámico", mm, tt),
        guardar_grafico(g_tmp, archivo_tmp, ancho = 18.5, alto = alto_tmp)
      )
    }
  }
}

# 12.5 Persistencia GJR: lollipop, no barras.
if (nrow(parametros_gjr) > 0) {
  df_pers = parametros_gjr %>%
    mutate(
      Activo = factor(Activo, levels = names(pal_activos)[names(pal_activos) %in% unique(Activo)]),
      Etiqueta = scales::number(Persistencia_aprox, accuracy = 0.001)
    )

  y_min_pers = max(0, min(df_pers$Persistencia_aprox, na.rm = TRUE) - 0.006)
  y_max_pers = max(1.002, max(df_pers$Persistencia_aprox, na.rm = TRUE) + 0.004)

  g_pers = ggplot(df_pers, aes(x = Activo, y = Persistencia_aprox, color = Activo)) +
    geom_hline(yintercept = 1, linetype = "dashed", linewidth = 0.46, color = color_cero) +
    geom_segment(aes(xend = Activo, y = y_min_pers, yend = Persistencia_aprox), linewidth = 1.15, alpha = 0.55) +
    geom_point(size = 4.7) +
    geom_text(aes(label = Etiqueta), vjust = -1.05, size = tamano_valores_tfm_mm, color = color_texto, fontface = "bold") +
    facet_wrap(~ Muestra, scales = "free_x") +
    scale_color_manual(values = pal_activos, drop = FALSE) +
    coord_cartesian(ylim = c(y_min_pers, y_max_pers)) +
    scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
    labs(
      x = NULL,
      y = "Persistencia aproximada"
    ) +
    theme_tfm() +
    theme(axis.text.x = element_text(angle = 0, hjust = 0.5))

  rutas_graficos = anotar_ruta("GJR persistencia", guardar_grafico(g_pers, "11_GJR_persistencia_zoom_final.png", ancho = 13.5, alto = 7.3))

  df_dist = df_pers %>%
    mutate(
      Distancia_pos = 1 - Persistencia_aprox,
      Etiqueta = paste0(scales::number(100 * Distancia_pos, accuracy = 0.01), " p.p.")
    )

  g_dist = ggplot(df_dist, aes(x = Activo, y = Distancia_pos, color = Activo)) +
    geom_hline(yintercept = 0, linewidth = 0.46, color = color_cero) +
    geom_segment(aes(xend = Activo, y = 0, yend = Distancia_pos), linewidth = 1.15, alpha = 0.55) +
    geom_point(size = 4.7) +
    geom_text(aes(label = Etiqueta), vjust = -0.95, size = tamano_valores_tfm_mm, color = color_texto, fontface = "bold") +
    facet_wrap(~ Muestra, scales = "free_x") +
    scale_color_manual(values = pal_activos, drop = FALSE) +
    scale_y_continuous(labels = scales::label_number(accuracy = 0.001), expand = expansion(mult = c(0.08, 0.22))) +
    labs(
      x = NULL,
      y = "|1 - persistencia|"
    ) +
    theme_tfm()

  rutas_graficos = anotar_ruta("GJR distancia a uno", guardar_grafico(g_dist, "11b_GJR_distancia_a_uno_final.png", ancho = 13.5, alto = 7.3))
}

# 12.6 Asimetría gamma: lollipop con significancia, no barras.
if (nrow(parametros_gjr) > 0) {
  df_gamma = parametros_gjr %>%
    mutate(
      Activo = factor(Activo, levels = names(pal_activos)[names(pal_activos) %in% unique(Activo)]),
      Etiqueta = ifelse(sig_gamma1 == "n.s.", "n.s.", paste0(scales::number(gamma1, accuracy = 0.001), "\n", sig_gamma1)),
      Significativo = ifelse(gamma_significativo_5pct, "Significativo al 5%", "No significativo al 5%")
    )

  g_gamma = ggplot(df_gamma, aes(x = Activo, y = gamma1, color = Activo, shape = Significativo, alpha = Significativo)) +
    geom_hline(yintercept = 0, linewidth = 0.46, color = color_cero) +
    geom_segment(aes(xend = Activo, y = 0, yend = gamma1), linewidth = 1.15) +
    geom_point(size = 4.9) +
    geom_text(aes(label = Etiqueta), vjust = ifelse(df_gamma$gamma1 >= 0, -0.72, 1.25), size = tamano_valores_tfm_mm, color = color_texto, fontface = "bold") +
    facet_wrap(~ Muestra, scales = "free_x") +
    scale_color_manual(values = pal_activos, drop = FALSE) +
    scale_shape_manual(values = c("Significativo al 5%" = 16, "No significativo al 5%" = 1)) +
    scale_alpha_manual(values = c("Significativo al 5%" = 0.95, "No significativo al 5%" = 0.45)) +
    scale_y_continuous(labels = scales::label_number(accuracy = 0.001), expand = expansion(mult = c(0.16, 0.26))) +
    labs(
      x = NULL,
      y = expression(gamma[1])
    ) +
    theme_tfm()

  rutas_graficos = anotar_ruta("GJR asimetría gamma", guardar_grafico(g_gamma, "12_GJR_asimetria_gamma_final.png", ancho = 13.5, alto = 7.3))
}

# 12.7 TCI medio resumen: puntos comparativos, sin líneas.
# No se conectan categorías porque "muestra completa" y "rolling" son dos
# enfoques de estimación, no una evolución temporal.
if (nrow(resumen_connectedness) > 0) {
  df_tci_resumen = resumen_connectedness %>%
    filter(Bloque %in% c("Muestra completa", "Dinámica rolling")) %>%
    mutate(
      Tipo_datos = factor(Tipo_datos, levels = names(pal_tipo)),
      Bloque = factor(Bloque, levels = c("Muestra completa", "Dinámica rolling")),
      Etiqueta = scales::number(TCI_medio, accuracy = 0.1)
    )

  g_tci_resumen = ggplot(df_tci_resumen, aes(x = Bloque, y = TCI_medio, color = Tipo_datos)) +
    geom_point(size = 4.8, position = position_dodge(width = 0.42)) +
    geom_text(aes(label = Etiqueta), vjust = -0.90, size = tamano_valores_tfm_mm, color = color_texto, fontface = "bold",
              position = position_dodge(width = 0.42)) +
    facet_wrap(~ Muestra, ncol = 2) +
    scale_color_manual(values = pal_tipo, drop = FALSE) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0.03, 0.24))) +
    labs(
      x = NULL,
      y = "TCI medio"
    ) +
    theme_tfm() +
    theme(axis.text.x = element_text(angle = 0, hjust = 0.5))

  rutas_graficos = anotar_ruta("TCI medio resumen", guardar_grafico(g_tci_resumen, "13_TCI_medio_resumen_final.png", ancho = 13.8, alto = 7.6))
}

# 12.8 Heatmaps de correlación DCC media por subperiodo.
# IMPORTANTE: las correlaciones DCC pertenecen a [-1, 1]. 
# La escala de color se fija en ese intervalo para que la lectura sea teórica,
# homogénea y defendible en el TFM, aunque las medias observadas sean moderadas.
crear_heatmap_dcc = function(muestra_obj, orden_sp) {
  df = resumen_corr_dcc %>%
    filter(Muestra == muestra_obj) %>%
    mutate(
      Subperiodo_original = as.character(Subperiodo),
      Subperiodo = factor(Subperiodo_original, levels = orden_sp),
      Subperiodo_corto = factor_subperiodo_corto(Subperiodo_original, orden_sp),
      Par = factor(Par, levels = rev(sort(unique(Par)))),
      Etiqueta = scales::number(Media, accuracy = 0.01)
    )

  if (nrow(df) == 0) return(NULL)

  # Escala fija de correlación: [-1, 1].
  lim = 1

  df = df %>%
    mutate(Texto_color = color_texto)

  ggplot(df, aes(x = Subperiodo_corto, y = Par, fill = Media)) +
    geom_tile(color = "#FFFFFF", linewidth = 1.35, width = 0.98, height = 0.98) +
    geom_text(aes(label = Etiqueta, color = Texto_color), size = tamano_heatmap_tfm_mm, fontface = "bold", show.legend = FALSE) +
    scale_color_identity() +
    scale_fill_gradient2(
      low = heat_low,
      mid = heat_mid,
      high = heat_high,
      midpoint = 0,
      limits = c(-1, 1),
      breaks = c(-1, -0.5, 0, 0.5, 1),
      labels = scales::label_number(accuracy = 0.1),
      oob = scales::squish,
      name = NULL
    ) +
    guides(
      fill = guide_colorbar(
        title.position = "top",
        title.hjust = 0.5,
        label.position = "right",
        barheight = grid::unit(8.2, "cm"),
        barwidth = grid::unit(0.70, "cm"),
        frame.colour = "#D7D0C3",
        ticks.colour = "#5F6670"
      )
    ) +
    labs(
      x = NULL,
      y = NULL
    ) +
    theme_tfm() +
    theme(
      axis.text.x = element_text(angle = 0, hjust = 0.5, vjust = 0.5, lineheight = 0.95, size = tamano_texto_tfm_pt + 1),
      axis.text.y = element_text(size = tamano_texto_tfm_pt + 1),
      legend.position = "right",
      legend.title = element_blank(),
      legend.text = element_text(size = tamano_texto_tfm_pt, color = color_texto),
      panel.grid = element_blank(),
      plot.margin = margin(18, 38, 18, 28)
    )
}

g_heat_m1 = crear_heatmap_dcc("Muestra 1", orden_subperiodos(prep_m1))
g_heat_m2 = crear_heatmap_dcc("Muestra 2", orden_subperiodos(prep_m2))

if (!is.null(g_heat_m1)) {
  rutas_graficos = anotar_ruta("DCC media subperiodos M1", guardar_grafico(g_heat_m1, "14_DCC_media_subperiodos_Muestra_1_final.png", ancho = 17.8, alto = 8.6))
}
if (!is.null(g_heat_m2)) {
  rutas_graficos = anotar_ruta("DCC media subperiodos M2", guardar_grafico(g_heat_m2, "14_DCC_media_subperiodos_Muestra_2_final.png", ancho = 17.8, alto = 9.8))
}

# 12.9 TCI por subperiodos: dumbbell horizontal limpio.
if (!is.null(resumen_subperiodos) && nrow(resumen_subperiodos) > 0) {
  orden_sp_total = unique(c(orden_subperiodos(prep_m1), orden_subperiodos(prep_m2)))

  df_tci_sub_base = resumen_subperiodos %>%
    mutate(
      Subperiodo = factor_subperiodo_corto(Bloque, orden_sp_total, invertir = TRUE),
      Tipo_datos = factor(Tipo_datos, levels = names(pal_tipo))
    )

  df_tci_wide = df_tci_sub_base %>%
    select(Muestra, Subperiodo, Tipo_datos, TCI_medio) %>%
    tidyr::pivot_wider(names_from = Tipo_datos, values_from = TCI_medio)

  df_tci_labels = df_tci_sub_base %>%
    left_join(df_tci_wide, by = c("Muestra", "Subperiodo")) %>%
    mutate(
      minimo = pmin(`Retornos`, `Volatilidad GJR-GARCH`, na.rm = TRUE),
      maximo = pmax(`Retornos`, `Volatilidad GJR-GARCH`, na.rm = TRUE),
      lado = dplyr::case_when(
        TCI_medio == minimo & TCI_medio == maximo & Tipo_datos == "Retornos" ~ "izquierda",
        TCI_medio == minimo & TCI_medio == maximo & Tipo_datos != "Retornos" ~ "derecha",
        TCI_medio == minimo ~ "izquierda",
        TRUE ~ "derecha"
      ),
      Etiqueta = scales::number(TCI_medio, accuracy = 0.1),
      x_label = ifelse(lado == "izquierda", TCI_medio - 0.70, TCI_medio + 0.70),
      hjust_label = ifelse(lado == "izquierda", 1, 0)
    )

  g_tci_sub = ggplot() +
    geom_segment(
      data = df_tci_wide,
      aes(x = pmin(`Retornos`, `Volatilidad GJR-GARCH`, na.rm = TRUE),
          xend = pmax(`Retornos`, `Volatilidad GJR-GARCH`, na.rm = TRUE),
          y = Subperiodo, yend = Subperiodo),
      linewidth = 1.05,
      color = "#CFC8BB",
      alpha = 0.90
    ) +
    geom_point(
      data = df_tci_labels,
      aes(x = TCI_medio, y = Subperiodo, color = Tipo_datos),
      size = 4.9
    ) +
    geom_text(
      data = df_tci_labels,
      aes(x = x_label, y = Subperiodo, label = Etiqueta, color = Tipo_datos, hjust = hjust_label),
      size = tamano_valores_tfm_mm,
      fontface = "bold",
      show.legend = FALSE
    ) +
    facet_wrap(~ Muestra, scales = "free_y", ncol = 2) +
    scale_color_manual(values = pal_tipo, drop = FALSE) +
    scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0.05, 0.28))) +
    labs(
      x = "TCI",
      y = NULL
    ) +
    theme_tfm() +
    theme(panel.grid.major.y = element_blank())

  rutas_graficos = anotar_ruta("TCI por subperiodos", guardar_grafico(g_tci_sub, "16_TCI_por_subperiodos_final.png", ancho = 16.0, alto = 9.0))
}


###########################################################################
# 13. EXPORTACIÓN DE CSV
###########################################################################

write.csv(volatilidades_gjr, file.path(dir_csv, "volatilidades_gjr.csv"), row.names = FALSE)
write.csv(residuos_gjr, file.path(dir_csv, "residuos_estandarizados_gjr.csv"), row.names = FALSE)
write.csv(corr_dcc, file.path(dir_csv, "correlaciones_dcc_largas.csv"), row.names = FALSE)
write.csv(dcc_intentos, file.path(dir_csv, "dcc_intentos_robustez.csv"), row.names = FALSE)
write.csv(warnings_log, file.path(dir_salida, "warnings_puntos7_8.csv"), row.names = FALSE)
capture.output(warnings_log, file = file.path(dir_salida, "warnings_puntos7_8.txt"))

if (!is.null(tci_dinamico) && nrow(tci_dinamico) > 0) {
  write.csv(tci_dinamico, file.path(dir_csv, "tci_dinamico.csv"), row.names = FALSE)
}

if (!is.null(net_dinamico) && nrow(net_dinamico) > 0) {
  write.csv(net_dinamico, file.path(dir_csv, "net_spillovers_dinamicos.csv"), row.names = FALSE)
}

###########################################################################
# 14. EXPORTACIÓN A EXCEL
###########################################################################

wb = openxlsx::createWorkbook()
hojas_usadas = character(0)

add_sheet = function(wb, nombre, datos) {
  if (is.null(datos)) return(invisible(NULL))
  if (is.data.frame(datos) && nrow(datos) == 0) return(invisible(NULL))

  nom = nombre_hoja(nombre, hojas_usadas)
  hojas_usadas <<- c(hojas_usadas, nom)

  openxlsx::addWorksheet(wb, nom)
  openxlsx::writeData(wb, nom, datos)

  header_style = openxlsx::createStyle(
    fgFill = "#245C7E",
    fontColour = "#FFFFFF",
    textDecoration = "bold",
    halign = "center",
    border = "Bottom",
    borderColour = "#FFFFFF"
  )

  openxlsx::addStyle(wb, nom, header_style, rows = 1, cols = 1:ncol(datos), gridExpand = TRUE)
  openxlsx::freezePane(wb, nom, firstRow = TRUE)
  openxlsx::setColWidths(wb, nom, cols = 1:ncol(datos), widths = "auto")
}

add_sheet(wb, "00_validacion_insumos", validacion_insumos)

add_sheet(wb, "01_ref_metodologicas", data.frame(
  Bloque = c(
    "Retornos y hechos estilizados",
    "GJR-GARCH",
    "DCC-GARCH",
    "Dependencia dinámica vs contagio",
    "Diebold-Yilmaz",
    "Criptomonedas y asimetría"
  ),
  Referencia = c(
    "Cont (2001)",
    "Glosten, Jagannathan y Runkle (1993)",
    "Engle (2002); Engle y Sheppard (2001)",
    "Forbes y Rigobon (2002)",
    "Diebold y Yilmaz (2012, 2014)",
    "Katsiampa (2017); Baur y Dimpfl (2018)"
  ),
  Funcion_en_el_script = c(
    "Justifica retornos, colas pesadas y clustering de volatilidad.",
    "Justifica el parámetro gamma de asimetría, interpretado con significancia.",
    "Justifica correlaciones condicionales dinámicas.",
    "Evita llamar contagio a toda correlación elevada.",
    "Justifica TCI, TO, FROM, NET y transmisores/receptores.",
    "Evita asumir que Bitcoin tiene asimetría estable tipo renta variable."
  ),
  stringsAsFactors = FALSE
))

add_sheet(wb, "02_gjr_parametros", parametros_gjr)
add_sheet(wb, "03_gjr_diagnosticos", diagnosticos_gjr)
add_sheet(wb, "03b_gjr_vs_sgarch", gjr_vs_sgarch)
add_sheet(wb, "04_dcc_parametros", parametros_dcc)
add_sheet(wb, "04b_dcc_intentos", dcc_intentos)
add_sheet(wb, "05_dcc_resumen_corr", resumen_corr_dcc)
add_sheet(wb, "06_connectedness_resumen", resumen_connectedness)
add_sheet(wb, "07_connectedness_subperiodos", resumen_subperiodos)
add_sheet(wb, "08_graficos", rutas_graficos)
add_sheet(wb, "09_warnings", warnings_log)

add_sheet(wb, "DY_ret_M1_full", if (!is.null(dy_ret_m1)) dy_ret_m1$tabla else NULL)
add_sheet(wb, "DY_ret_M2_full", if (!is.null(dy_ret_m2)) dy_ret_m2$tabla else NULL)
add_sheet(wb, "DY_vol_M1_full", if (!is.null(dy_vol_m1)) dy_vol_m1$tabla else NULL)
add_sheet(wb, "DY_vol_M2_full", if (!is.null(dy_vol_m2)) dy_vol_m2$tabla else NULL)

exportar_lista_sub = function(lista, prefijo) {
  if (length(lista) == 0) return(invisible(NULL))
  for (nm in names(lista)) {
    obj = lista[[nm]]
    if (!is.null(obj)) add_sheet(wb, paste0(prefijo, "_", nm), obj$tabla)
  }
}

exportar_lista_sub(dy_ret_sub_m1, "DY_R_M1")
exportar_lista_sub(dy_ret_sub_m2, "DY_R_M2")
exportar_lista_sub(dy_vol_sub_m1, "DY_V_M1")
exportar_lista_sub(dy_vol_sub_m2, "DY_V_M2")

openxlsx::saveWorkbook(wb, file.path(dir_salida, "Tablas_puntos7_8_TFM.xlsx"), overwrite = TRUE)

###########################################################################
# 15. INFORME DE VALIDACIÓN
###########################################################################

sink(file.path(dir_salida, "validacion_puntos7_8.txt"))
cat("VALIDACIÓN DEL SCRIPT PUNTOS 7 Y 8 - VERSIÓN CORREGIDA\n")
cat("=======================================\n\n")
cat("Carpeta de trabajo:\n", getwd(), "\n\n", sep = "")

cat("1. INSUMOS UTILIZADOS\n")
print(validacion_insumos)
cat("\n")

cat("2. PARÁMETROS GJR-GARCH\n")
print(parametros_gjr)
cat("\n")

cat("3. INTERPRETACIÓN DE GAMMA\n")
print(parametros_gjr %>% select(Muestra, Activo, gamma1, p_gamma1, sig_gamma1, Interpretacion_gamma_TFM))
cat("\n")

cat("4. COMPARACIÓN GJR VS SGARCH\n")
print(gjr_vs_sgarch)
cat("\n")

cat("5. DIAGNÓSTICOS GJR-GARCH\n")
print(diagnosticos_gjr)
cat("\n")

cat("6. PARÁMETROS DCC-GARCH\n")
print(parametros_dcc)
cat("\n")

cat("7. INTENTOS DCC-GARCH Y CONVERGENCIA\n")
print(dcc_intentos)
cat("\n")

cat("8. RESUMEN CORRELACIONES DCC\n")
print(resumen_corr_dcc)
cat("\n")

cat("9. RESUMEN CONNECTEDNESS MUESTRA COMPLETA Y DINÁMICA\n")
print(resumen_connectedness)
cat("\n")

cat("10. RESUMEN CONNECTEDNESS POR SUBPERIODOS\n")
print(resumen_subperiodos)
cat("\n")

cat("11. GRÁFICOS GENERADOS\n")
print(rutas_graficos)
cat("\n")

cat("12. AVISOS CAPTURADOS DURANTE LA EJECUCIÓN\n")
if (nrow(warnings_log) == 0) {
  cat("No se capturaron avisos técnicos relevantes.\n\n")
} else {
  print(warnings_log)
  cat("\n")
}

cat("13. NOTAS METODOLÓGICAS PARA REDACCIÓN\n")
cat("- La asimetría GJR no se interpreta solo por el signo de gamma1; se usa gamma1 y p_gamma1.\n")
cat("- Si gamma1 > 0 pero p_gamma1 es alto, la lectura correcta es: no hay evidencia robusta de asimetría.\n")
cat("- El DCC-GARCH se estima con una rutina robusta de solvers; revisar la hoja 04b_dcc_intentos.\n")
cat("- Convergencia_DCC = 0 y sin warning crítico es el caso ideal.\n")
cat("- Si no hay ajuste completamente limpio, se conserva el mejor ajuste y se interpreta con cautela.\n")
cat("- Retornos y volatilidades miden mecanismos distintos: innovaciones de precios vs transmisión de riesgo.\n")
cat("- Correlación dinámica o TCI alto no equivale automáticamente a contagio en sentido Forbes-Rigobon.\n")
sink()

###########################################################################
# 16. MENSAJE FINAL
###########################################################################

cat("\nProceso terminado correctamente.\n")
cat("Revisa la carpeta: ", normalizePath(dir_salida), "\n")
cat("Excel principal: ", normalizePath(file.path(dir_salida, "Tablas_puntos7_8_TFM.xlsx")), "\n")
cat("Validación: ", normalizePath(file.path(dir_salida, "validacion_puntos7_8.txt")), "\n")
cat("Gráficos: ", normalizePath(dir_graficos), "\n")
cat("CSV grandes: ", normalizePath(dir_csv), "\n")
cat("Avisos capturados: ", normalizePath(file.path(dir_salida, "warnings_puntos7_8.csv")), "\n\n")

cat("Resumen de insumos:\n")
print(validacion_insumos)

cat("\nLectura de gamma GJR:\n")
print(parametros_gjr %>% select(Muestra, Activo, gamma1, p_gamma1, sig_gamma1, Interpretacion_gamma_TFM))

cat("\nIntentos DCC elegidos:\n")
print(dcc_intentos %>% filter(Estado %in% c("Convergencia limpia", "Convergencia numérica 0 con warning", "Ajuste sin código de convergencia ni warning crítico")) %>% group_by(Muestra) %>% slice(1) %>% ungroup())

cat("\nResumen connectedness:\n")
print(resumen_connectedness)

cat("\nListo. Los gráficos se han guardado en PNG y PDF con paleta unificada.\n")

