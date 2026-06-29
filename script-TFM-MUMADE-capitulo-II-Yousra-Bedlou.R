
rm(list = ls())
options(stringsAsFactors = FALSE)
options(scipen = 999)

###########################################################################
# 0. PAQUETES
###########################################################################

paquetes = c(
  "dplyr", "tidyr", "lubridate", "ggplot2", "moments",
  "tseries", "FinTS", "openxlsx", "zoo", "stringi", "scales"
)

# Paquetes opcionales para exportar gráficos con calidad alta.
# Si no se instalan, el script sigue funcionando con los dispositivos gráficos base de R.
paquetes_opcionales_graficos = c("ragg", "svglite")

instalar_si_falta = function(p) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, dependencies = TRUE)
  }
}

instalar_si_falta_opcional = function(p) {
  if (!requireNamespace(p, quietly = TRUE)) {
    try(install.packages(p, dependencies = TRUE), silent = TRUE)
  }
}

invisible(lapply(paquetes, instalar_si_falta))
invisible(lapply(paquetes_opcionales_graficos, instalar_si_falta_opcional))
invisible(lapply(paquetes, library, character.only = TRUE))

###########################################################################
# 1. CONFIGURACIÓN GENERAL
###########################################################################

# Si los archivos no están en la carpeta de trabajo, el script pedirá que los
# selecciones manualmente con una ventana emergente.
archivo_wti = "WTI_Investing_2006_2026.csv"
archivo_sp  = "SP500_Investing_2006_2026.csv"
archivo_oro = "GOLD_Investing_2006_2026.csv"
archivo_btc = "BTC_Investing_2010_2026.csv"

# Fechas de trabajo.
fecha_inicio_m1 = as.Date("2006-01-01")
fecha_fin_m1    = as.Date("2026-12-31")

# Decisión metodológica: Bitcoin se incorpora desde 2014.
fecha_inicio_m2 = as.Date("2014-01-01")
fecha_fin_m2    = as.Date("2026-12-31")

# Carpeta de salida.
dir_salida = "salidas_capituloII"
dir_graficos = file.path(dir_salida, "graficos")
if (!dir.exists(dir_salida)) dir.create(dir_salida, recursive = TRUE)
if (!dir.exists(dir_graficos)) dir.create(dir_graficos, recursive = TRUE)

# Calidad de exportación para TFM.
# 600 dpi genera imágenes grandes y aptas para impresión; PDF/SVG son vectoriales.
dpi_graficos = 600

###########################################################################
# 1B. ESTILO GRÁFICO UNIFICADO
###########################################################################

# Paleta sobria alineada con la temática financiera, energía, refugio y cripto.
pal_activos = c(
  "WTI" = "#B65D3B",       # cobre/petróleo
  "S&P 500" = "#245C7E",   # azul institucional
  "Oro" = "#C6A12B",       # dorado
  "Bitcoin" = "#E08A24"    # naranja Bitcoin
)

color_fondo = "#FFFFFF"        # blanco puro para fondo general, panel, leyenda y exportación
color_grid = "#E8E1D6"         # rejilla suave beige, como en la versión editorial original
color_marco_activo = "#EFE8DC" # franja/marco beige de las facetas de cada activo
color_texto = "#20242A"

# Tamaño tipográfico único para que todos los textos del gráfico se vean uniformes
# cuando se inserten en Word. En theme() se trabaja en puntos; en geom_label()
# se trabaja en mm, por eso se calcula la equivalencia.
tamano_texto_tfm_pt = 14
tamano_texto_tfm_mm = tamano_texto_tfm_pt / 2.845276

# Importante:
#   - Fondo blanco puro (#FFFFFF), muy blanco tipo folio.
#   - Se conserva el marco/franja beige de las facetas.
#   - No hay títulos, subtítulos ni notas/captions dentro de las imágenes.
#   - Toda la tipografía visible del gráfico usa el mismo tamaño base.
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
      plot.margin = margin(t = 8, r = 10, b = 8, l = 10),
      strip.text = element_text(color = color_texto, face = "bold", size = base_size),
      strip.background = element_rect(fill = color_marco_activo, color = NA),
      legend.position = "bottom",
      legend.title = element_blank(),
      legend.text = element_text(color = color_texto, size = base_size),
      panel.spacing = grid::unit(1.35, "lines")
    )
}

escala_fecha_tfm = function() {
  scale_x_date(date_breaks = "2 years", date_labels = "%Y",
               expand = expansion(mult = c(0.01, 0.01)))
}


###########################################################################
# 2. FUNCIONES AUXILIARES
###########################################################################

normalizar_nombre = function(x) {
  x = stringi::stri_trans_general(x, "Latin-ASCII")
  x = tolower(x)
  x = gsub("[^a-z0-9]", "", x)
  x
}

resolver_archivo = function(nombre_esperado, etiqueta) {
  # Búsqueda robusta:
  # 1) nombre exacto;
  # 2) variantes típicas .csv / .csv.csv;
  # 3) búsqueda automática en la carpeta de trabajo;
  # 4) selección manual si no hay coincidencia clara.

  candidatos_directos = unique(c(
    nombre_esperado,
    sub("\\.csv\\.csv$", ".csv", nombre_esperado, ignore.case = TRUE),
    paste0(sub("\\.csv$", "", nombre_esperado, ignore.case = TRUE), ".csv"),
    paste0(nombre_esperado, ".csv")
  ))

  candidatos_directos = candidatos_directos[nzchar(candidatos_directos)]

  for (cand in candidatos_directos) {
    if (file.exists(cand)) return(normalizePath(cand, winslash = "/", mustWork = TRUE))
  }

  archivos_csv = list.files(getwd(), pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE)
  archivos_csv = archivos_csv[!grepl("^~\\$", basename(archivos_csv))]

  etiqueta_norm = normalizar_nombre(etiqueta)
  nombres_norm = normalizar_nombre(basename(archivos_csv))

  patrones = switch(
    etiqueta_norm,
    "wti" = c("wti", "crude", "oil"),
    "sp500" = c("sp500", "spx", "syp500", "sandp500", "s&p500"),
    "syp500" = c("sp500", "spx", "syp500", "sandp500", "s&p500"),
    "oro" = c("gold", "oro", "xau"),
    "bitcoin" = c("bitcoin", "btc"),
    etiqueta_norm
  )

  idx = which(Reduce(`|`, lapply(normalizar_nombre(patrones), function(pat) grepl(pat, nombres_norm))))

  if (length(idx) == 1) {
    cat("\nArchivo detectado automáticamente para ", etiqueta, ": ",
        basename(archivos_csv[idx]), "\n", sep = "")
    return(normalizePath(archivos_csv[idx], winslash = "/", mustWork = TRUE))
  }

  cat("\nNo encuentro de forma inequívoca el archivo de ", etiqueta, ".\n", sep = "")
  cat("Nombre esperado: ", nombre_esperado, "\n", sep = "")
  if (length(idx) > 1) {
    cat("Hay varias posibles coincidencias:\n")
    cat(paste0("  - ", basename(archivos_csv[idx]), collapse = "\n"), "\n")
  }
  cat("Selecciona manualmente el archivo CSV de ", etiqueta, ".\n", sep = "")

  ruta = file.choose()
  if (!file.exists(ruta)) stop(paste0("No se ha podido localizar el archivo de ", etiqueta, "."))
  normalizePath(ruta, winslash = "/", mustWork = TRUE)
}
# Convierte números de Investing.com en formato europeo sin romper decimales.
# Problema que corrige:
#   Si read.csv ya convierte "101,38" en numeric 101.38 y después eliminamos ".",
#   el WTI pasa erróneamente a 10138. Por eso esta función:
#   1) devuelve directamente los numeric;
#   2) para character, elimina puntos de miles y cambia coma decimal por punto.
parse_num_investing = function(x) {
  if (is.numeric(x)) return(as.numeric(x))

  x = as.character(x)
  x = trimws(x)
  x[x %in% c("", "-", "NA", "N/A", "null", "NULL")] = NA_character_
  x = gsub("%", "", x, fixed = TRUE)
  x = gsub(" ", "", x, fixed = TRUE)
  x = gsub("\u00A0", "", x, fixed = TRUE)

  # Si contiene coma, asumimos formato europeo:
  #   6.528,52 -> 6528.52
  #   101,38   -> 101.38
  tiene_coma = grepl(",", x, fixed = TRUE)

  x2 = x
  x2[tiene_coma] = gsub("\\.", "", x2[tiene_coma])
  x2[tiene_coma] = gsub(",", ".", x2[tiene_coma], fixed = TRUE)

  # Si no contiene coma, puede venir ya como 101.38 o 6528.52.
  # En ese caso NO eliminamos el punto.
  suppressWarnings(as.numeric(x2))
}

# Lectura robusta de CSV de Investing.com.
leer_investing = function(ruta, nombre_activo) {
  if (!file.exists(ruta)) {
    stop(paste0("No se encuentra el archivo: ", ruta))
  }
  
  lineas = readLines(ruta, warn = FALSE, encoding = "UTF-8")
  if (length(lineas) < 2) stop(paste0("El archivo ", ruta, " no contiene datos suficientes."))
  
  # Investing a veces descarga cada línea encerrada entre comillas y con comillas dobles.
  lineas = gsub("^\ufeff", "", lineas)
  lineas = gsub('^"|"$', "", lineas)
  lineas = gsub('""', '"', lineas)
  texto = paste(lineas, collapse = "\n")
  
  datos = tryCatch(
    read.csv(text = texto, sep = ",", dec = ",", quote = '"',
             check.names = FALSE, stringsAsFactors = FALSE,
             colClasses = "character"),
    error = function(e) NULL
  )
  
  if (is.null(datos) || ncol(datos) < 2) {
    stop(paste0("No se ha podido leer correctamente el CSV de ", nombre_activo,
                ". Revisa separador, comillas o formato del archivo."))
  }
  
  nombres_norm = normalizar_nombre(names(datos))
  
  pos_fecha = which(nombres_norm %in% c("fecha", "date"))
  if (length(pos_fecha) == 0) pos_fecha = grep("fecha|date", nombres_norm)
  if (length(pos_fecha) == 0) {
    stop(paste0("No encuentro columna de fecha en ", ruta,
                ". Columnas detectadas: ", paste(names(datos), collapse = ", ")))
  }
  
  pos_precio = which(nombres_norm %in% c("ultimo", "last", "price", "cierre", "close"))
  if (length(pos_precio) == 0) pos_precio = grep("ultimo|last|price|cierre|close", nombres_norm)
  if (length(pos_precio) == 0) {
    stop(paste0("No encuentro columna de precio/último en ", ruta,
                ". Columnas detectadas: ", paste(names(datos), collapse = ", ")))
  }
  
  col_fecha = names(datos)[pos_fecha[1]]
  col_precio = names(datos)[pos_precio[1]]
  
  fecha_raw = as.character(datos[[col_fecha]])
  fecha = suppressWarnings(as.Date(fecha_raw, format = "%d.%m.%Y"))
  if (all(is.na(fecha))) fecha = suppressWarnings(lubridate::dmy(fecha_raw))
  if (all(is.na(fecha))) fecha = suppressWarnings(lubridate::ymd(fecha_raw))
  
  precio = parse_num_investing(datos[[col_precio]])
  
  salida = data.frame(
    Fecha = fecha,
    Precio = precio,
    stringsAsFactors = FALSE
  )
  
  n_filas_originales = nrow(salida)
  n_fechas_na = sum(is.na(salida$Fecha))
  n_precios_na_originales = sum(is.na(salida$Precio))
  
  # Quita filas sin fecha. Las filas sin precio se conservan como NA para no mezclar calendarios.
  salida = salida[!is.na(salida$Fecha), ]
  
  if (any(duplicated(salida$Fecha))) {
    fechas_dup = unique(salida$Fecha[duplicated(salida$Fecha)])
    stop(paste0("El archivo de ", nombre_activo, " tiene fechas duplicadas. Revisa: ",
                paste(head(fechas_dup, 10), collapse = ", ")))
  }
  
  # Detecta precios no positivos. No se pueden usar en log-retornos.
  fechas_no_positivas = as.Date(character(0))
  valores_no_positivos = numeric(0)
  pos_no_pos = which(!is.na(salida$Precio) & salida$Precio <= 0)
  if (length(pos_no_pos) > 0) {
    fechas_no_positivas = salida$Fecha[pos_no_pos]
    valores_no_positivos = salida$Precio[pos_no_pos]
    warning(paste0(
      "El activo ", nombre_activo, " contiene ", length(pos_no_pos),
      " precio(s) <= 0. Se marcarán como NA para evitar log-retornos inválidos: ",
      paste(paste(fechas_no_positivas, valores_no_positivos, sep = " = "), collapse = "; ")
    ))
    salida$Precio[pos_no_pos] = NA_real_
  }
  
  salida = salida %>% arrange(Fecha)
  names(salida)[names(salida) == "Precio"] = nombre_activo
  
  attr(salida, "archivo") = ruta
  attr(salida, "filas_originales") = n_filas_originales
  attr(salida, "fechas_na") = n_fechas_na
  attr(salida, "precios_na_originales") = n_precios_na_originales
  attr(salida, "columna_fecha") = col_fecha
  attr(salida, "columna_precio") = col_precio
  attr(salida, "columnas_detectadas") = paste(names(datos), collapse = ", ")
  attr(salida, "fechas_no_positivas") = fechas_no_positivas
  attr(salida, "valores_no_positivos") = valores_no_positivos
  
  salida
}

obtener_no_positivos = function(obj, activo) {
  fechas = attr(obj, "fechas_no_positivas")
  valores = attr(obj, "valores_no_positivos")
  if (length(fechas) == 0) {
    return(data.frame(Activo = character(0), Fecha = as.Date(character(0)), Precio = numeric(0)))
  }
  data.frame(Activo = activo, Fecha = fechas, Precio = valores, stringsAsFactors = FALSE)
}

limpiar_nombre_activo = function(x) {
  x = gsub("^r_", "", x)
  dplyr::recode(x, "WTI" = "WTI", "SP500" = "S&P 500", "Oro" = "Oro", "Bitcoin" = "Bitcoin")
}

# Crea muestra con fechas comunes y calcula log-retornos.
crear_muestra = function(precios_wide, activos, fecha_inicio, fecha_fin, nombre_muestra,
                          incidencias_no_positivas = NULL) {
  
  faltan = setdiff(activos, names(precios_wide))
  if (length(faltan) > 0) {
    stop(paste0("Faltan columnas para crear ", nombre_muestra, ": ", paste(faltan, collapse = ", ")))
  }
  
  precios_rango = precios_wide %>%
    select(Fecha, all_of(activos)) %>%
    filter(Fecha >= fecha_inicio, Fecha <= fecha_fin) %>%
    arrange(Fecha)
  
  n_rango = nrow(precios_rango)
  
  if (n_rango < 50) stop(paste0(nombre_muestra, " tiene menos de 50 filas en el rango temporal."))
  if (any(duplicated(precios_rango$Fecha))) stop(paste0(nombre_muestra, " tiene fechas duplicadas."))
  
  # Por seguridad, cualquier precio <= 0 que quede se marca como NA.
  for (a in activos) {
    precios_rango[[a]][!is.na(precios_rango[[a]]) & precios_rango[[a]] <= 0] = NA_real_
  }
  
  # Fechas comunes: filas con precios disponibles para todos los activos de la muestra.
  precios_comunes = precios_rango %>%
    filter(if_all(all_of(activos), ~ !is.na(.x)))
  
  n_comunes = nrow(precios_comunes)
  if (n_comunes < 50) stop(paste0(nombre_muestra, " tiene menos de 50 fechas comunes."))
  
  if (any(as.matrix(precios_comunes[, activos]) <= 0, na.rm = TRUE)) {
    stop(paste0(nombre_muestra, " aún contiene precios <= 0 tras la limpieza."))
  }
  
  retornos = precios_comunes %>%
    arrange(Fecha) %>%
    mutate(across(all_of(activos),
                  ~ 100 * (log(.x) - log(dplyr::lag(.x))),
                  .names = "r_{.col}")) %>%
    select(Fecha, starts_with("r_")) %>%
    filter(if_all(starts_with("r_"), ~ !is.na(.x) & is.finite(.x)))
  
  # Si hay una fecha con precio no positivo excluida, se elimina también el
  # retorno de la primera fecha común posterior.
  fechas_retorno_bloqueadas = as.Date(character(0))
  if (!is.null(incidencias_no_positivas) && nrow(incidencias_no_positivas) > 0) {
    inc = incidencias_no_positivas %>%
      filter(Activo %in% activos, Fecha >= fecha_inicio, Fecha <= fecha_fin)
    if (nrow(inc) > 0) {
      for (f in inc$Fecha) {
        siguiente = precios_comunes$Fecha[precios_comunes$Fecha > f]
        if (length(siguiente) > 0) {
          fechas_retorno_bloqueadas = c(fechas_retorno_bloqueadas, min(siguiente))
        }
      }
      fechas_retorno_bloqueadas = unique(fechas_retorno_bloqueadas)
      retornos = retornos %>% filter(!(Fecha %in% fechas_retorno_bloqueadas))
    }
  }
  
  if (any(duplicated(retornos$Fecha))) stop(paste0("Los retornos de ", nombre_muestra, " tienen fechas duplicadas."))
  if (any(!is.finite(as.matrix(retornos[, startsWith(names(retornos), "r_")])))) {
    stop(paste0("Los retornos de ", nombre_muestra, " contienen NA/Inf."))
  }
  
  list(
    precios = precios_comunes,
    retornos = retornos,
    n_rango = n_rango,
    n_fechas_comunes_precios = n_comunes,
    n_retornos = nrow(retornos),
    fechas_retorno_bloqueadas = fechas_retorno_bloqueadas,
    fecha_inicio_real_precios = min(precios_comunes$Fecha),
    fecha_fin_real_precios = max(precios_comunes$Fecha),
    fecha_inicio_real_retornos = min(retornos$Fecha),
    fecha_fin_real_retornos = max(retornos$Fecha)
  )
}

asignar_subperiodo_m1 = function(fecha) {
  dplyr::case_when(
    fecha >= as.Date("2006-01-01") & fecha <= as.Date("2009-12-31") ~ "2006-2009 Crisis financiera global y shock petrolero",
    fecha >= as.Date("2010-01-01") & fecha <= as.Date("2012-12-31") ~ "2010-2012 Crisis deuda soberana europea",
    fecha >= as.Date("2013-01-01") & fecha <= as.Date("2019-12-31") ~ "2013-2019 Reordenación energética y expansión pre-COVID",
    fecha >= as.Date("2020-01-01") & fecha <= as.Date("2021-12-31") ~ "2020-2021 Crisis COVID-19",
    fecha >= as.Date("2022-01-01") & fecha <= as.Date("2026-12-31") ~ "2022-2026 Guerra Ucrania, inflación y tipos",
    TRUE ~ NA_character_
  )
}

asignar_subperiodo_m2 = function(fecha) {
  dplyr::case_when(
    fecha >= as.Date("2014-01-01") & fecha <= as.Date("2016-12-31") ~ "2014-2016 Bitcoin inicial y caída petróleo",
    fecha >= as.Date("2017-01-01") & fecha <= as.Date("2019-12-31") ~ "2017-2019 Maduración cripto pre-COVID",
    fecha >= as.Date("2020-01-01") & fecha <= as.Date("2021-12-31") ~ "2020-2021 COVID-19 y liquidez global",
    fecha >= as.Date("2022-01-01") & fecha <= as.Date("2026-12-31") ~ "2022-2026 Guerra, inflación, tipos y repricing",
    TRUE ~ NA_character_
  )
}

pasar_largo_retornos = function(retornos) {
  retornos %>%
    pivot_longer(cols = starts_with("r_"), names_to = "Activo", values_to = "Retorno") %>%
    mutate(Activo = limpiar_nombre_activo(Activo))
}

descriptivos_generales = function(retornos_largos, por_subperiodo = FALSE) {
  grupo = if (por_subperiodo) c("Subperiodo", "Activo") else "Activo"
  retornos_largos %>%
    group_by(across(all_of(grupo))) %>%
    summarise(
      Observaciones = sum(!is.na(Retorno)),
      Media = mean(Retorno, na.rm = TRUE),
      Mediana = median(Retorno, na.rm = TRUE),
      Maximo = max(Retorno, na.rm = TRUE),
      Minimo = min(Retorno, na.rm = TRUE),
      Desv_tipica = sd(Retorno, na.rm = TRUE),
      Asimetria = moments::skewness(Retorno, na.rm = TRUE),
      Curtosis = moments::kurtosis(Retorno, na.rm = TRUE),
      Jarque_Bera_pvalor = tryCatch(tseries::jarque.bera.test(Retorno)$p.value, error = function(e) NA_real_),
      .groups = "drop"
    ) %>%
    mutate(across(where(is.numeric), ~ round(.x, 6)))
}

safe_adf = function(x) {
  x = na.omit(as.numeric(x))
  if (length(x) < 30) return(NA_real_)
  tryCatch(tseries::adf.test(x)$p.value, error = function(e) NA_real_, warning = function(w) suppressWarnings(tseries::adf.test(x)$p.value))
}

safe_pp = function(x) {
  x = na.omit(as.numeric(x))
  if (length(x) < 30) return(NA_real_)
  tryCatch(tseries::pp.test(x)$p.value, error = function(e) NA_real_, warning = function(w) suppressWarnings(tseries::pp.test(x)$p.value))
}

safe_arch = function(x, lags = 12) {
  x = na.omit(as.numeric(x))
  if (length(x) < (lags + 30)) return(NA_real_)
  tryCatch(FinTS::ArchTest(x, lags = lags)$p.value, error = function(e) NA_real_)
}

decision_raiz = function(p) {
  ifelse(is.na(p), "No calculado", ifelse(p < 0.05, "Rechaza raíz unitaria", "No rechaza raíz unitaria"))
}

decision_arch = function(p) {
  ifelse(is.na(p), "No calculado", ifelse(p < 0.05, "Rechaza ausencia de ARCH", "No rechaza ausencia de ARCH"))
}

diagnostico_contrastes = function(adf_r, pp_r, arch_p) {
  estacionaria = !is.na(adf_r) && !is.na(pp_r) && adf_r < 0.05 && pp_r < 0.05
  arch = !is.na(arch_p) && arch_p < 0.05
  if (estacionaria && arch) return("Retornos estacionarios con efectos ARCH")
  if (estacionaria && !arch) return("Retornos estacionarios sin evidencia fuerte de ARCH")
  if (!estacionaria && arch) return("Evidencia mixta de estacionariedad con efectos ARCH")
  "Revisar propiedades de la serie"
}

crear_contrastes = function(precios, retornos, activos, nombre_muestra) {
  res = lapply(activos, function(a) {
    r = paste0("r_", a)
    adf_precios = safe_adf(precios[[a]])
    adf_ret = safe_adf(retornos[[r]])
    pp_ret = safe_pp(retornos[[r]])
    arch_p = safe_arch(retornos[[r]], lags = 12)
    data.frame(
      Muestra = nombre_muestra,
      Activo = limpiar_nombre_activo(a),
      ADF_precios_pvalor = round(adf_precios, 6),
      Decision_ADF_precios = decision_raiz(adf_precios),
      ADF_retornos_pvalor = round(adf_ret, 6),
      Decision_ADF_retornos = decision_raiz(adf_ret),
      PP_retornos_pvalor = round(pp_ret, 6),
      Decision_PP_retornos = decision_raiz(pp_ret),
      ARCH_LM_pvalor = round(arch_p, 6),
      Decision_ARCH = decision_arch(arch_p),
      Diagnostico = diagnostico_contrastes(adf_ret, pp_ret, arch_p),
      stringsAsFactors = FALSE
    )
  })
  bind_rows(res)
}

correlaciones_largas = function(retornos, nombre_muestra, por_subperiodo = FALSE) {
  cols_r = names(retornos)[grepl("^r_", names(retornos))]
  calc_corr = function(df, sub = "Muestra completa") {
    matriz = cor(df[, cols_r], use = "pairwise.complete.obs")
    comb = t(combn(cols_r, 2))
    data.frame(
      Muestra = nombre_muestra,
      Subperiodo = sub,
      Activo_1 = limpiar_nombre_activo(comb[, 1]),
      Activo_2 = limpiar_nombre_activo(comb[, 2]),
      Correlacion = round(mapply(function(a, b) matriz[a, b], comb[, 1], comb[, 2]), 6),
      stringsAsFactors = FALSE
    )
  }
  if (!por_subperiodo) return(calc_corr(retornos))
  retornos %>%
    group_split(Subperiodo) %>%
    lapply(function(df) calc_corr(df, unique(df$Subperiodo))) %>%
    bind_rows()
}

normalizar_base100 = function(precios, activos) {
  precios %>%
    select(Fecha, all_of(activos)) %>%
    pivot_longer(cols = -Fecha, names_to = "Activo", values_to = "Precio") %>%
    group_by(Activo) %>%
    arrange(Fecha, .by_group = TRUE) %>%
    mutate(Indice = 100 * Precio / dplyr::first(Precio[!is.na(Precio)])) %>%
    ungroup() %>%
    mutate(Activo = limpiar_nombre_activo(Activo))
}

volatilidad_movil = function(retornos, ventana = 30) {
  retornos %>%
    arrange(Fecha) %>%
    mutate(across(starts_with("r_"),
                  ~ zoo::rollapply(.x, width = ventana, FUN = sd, fill = NA, align = "right"),
                  .names = "vol_{.col}")) %>%
    select(Fecha, starts_with("vol_r_")) %>%
    pivot_longer(cols = -Fecha, names_to = "Activo", values_to = "Volatilidad") %>%
    mutate(Activo = gsub("^vol_", "", Activo), Activo = limpiar_nombre_activo(Activo))
}


# -------------------------------------------------------------------------
# Bandas temporales y etiquetas de episodios
# -------------------------------------------------------------------------
# Sombreado metodológico para los episodios relevantes del TFM.
# Se usan SOLO los episodios que aportan lectura financiera clara:
#   - Crisis financiera global.
#   - COVID-19.
#   - Tensión Rusia-Ucrania.
#

bandas_episodios = data.frame(
  Inicio = as.Date(c("2007-07-01", "2020-02-01", "2022-02-24")),
  Fin    = as.Date(c("2009-06-30", "2021-12-31", "2024-12-31")),
  # Etiquetas partidas en dos líneas cuando son largas para que se lean bien
  # en Word y no invadan otras zonas del gráfico.
  Etiqueta = c(
    "Crisis\nfinanciera\nglobal",
    "COVID-19",
    "Tensión\nRusia-Ucrania"
  ),
  Fill = c(
    "#D8D1E6",  # violeta-gris suave para crisis financiera
    "#F4D9D2",  # salmón muy claro para COVID-19
    "#DCEAF6"   # azul muy claro para tensión Rusia-Ucrania
  ),
  Alpha = c(0.42, 0.35, 0.38),
  stringsAsFactors = FALSE
)

# Las dos muestras usan la misma definición de episodios. La función de
# preparación recorta automáticamente según las fechas disponibles.
episodios_m1 = bandas_episodios
episodios_m2 = bandas_episodios

preparar_anotaciones_episodios = function(datos_plot, episodios, variable_y,
                                           margen_etiqueta = 0.12,
                                           margen_superior = 0.28) {
  fecha_min = min(datos_plot$Fecha, na.rm = TRUE)
  fecha_max = max(datos_plot$Fecha, na.rm = TRUE)

  episodios_plot = episodios %>%
    filter(Fin >= fecha_min, Inicio <= fecha_max) %>%
    mutate(
      Inicio_plot = as.Date(pmax(as.numeric(Inicio), as.numeric(fecha_min)), origin = "1970-01-01"),
      Fin_plot    = as.Date(pmin(as.numeric(Fin),    as.numeric(fecha_max)), origin = "1970-01-01"),
      Centro      = Inicio_plot + floor(as.numeric(Fin_plot - Inicio_plot) / 2)
    ) %>%
    filter(Inicio_plot <= Fin_plot)

  y_pos = datos_plot %>%
    filter(!is.na(.data[[variable_y]]), is.finite(.data[[variable_y]])) %>%
    group_by(Activo) %>%
    summarise(
      y_min = min(.data[[variable_y]], na.rm = TRUE),
      y_max = max(.data[[variable_y]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      y_span = y_max - y_min,
      y_span = ifelse(!is.finite(y_span) | y_span <= 0, pmax(abs(y_max), 1), y_span),
      y_label = y_max + margen_etiqueta * y_span,
      y_blank = y_max + margen_superior * y_span,
      Fecha = fecha_min
    )

  list(
    bandas = episodios_plot,
    etiquetas = merge(y_pos, episodios_plot, by = NULL),
    limites = y_pos %>% select(Activo, Fecha, y_blank)
  )
}

capas_bandas_episodios = function(anotaciones) {
  list(
    ggplot2::geom_rect(
      data = anotaciones$bandas,
      aes(xmin = Inicio_plot, xmax = Fin_plot, ymin = -Inf, ymax = Inf,
          fill = Fill, alpha = Alpha),
      inherit.aes = FALSE,
      color = NA
    ),
    ggplot2::scale_fill_identity(guide = "none"),
    ggplot2::scale_alpha_identity(guide = "none"),
    ggplot2::geom_blank(
      data = anotaciones$limites,
      aes(x = Fecha, y = y_blank),
      inherit.aes = FALSE
    )
  )
}

capas_etiquetas_episodios = function(anotaciones) {
  ggplot2::geom_text(
    data = anotaciones$etiquetas,
    aes(x = Centro, y = y_label, label = Etiqueta),
    inherit.aes = FALSE,
    color = "#3F4650",
    fontface = "bold",
    size = 3.2,
    lineheight = 0.90,
    hjust = 0.5,
    vjust = 0.5
  )
}

# -------------------------------------------------------------------------
# Límites simétricos para histogramas
# -------------------------------------------------------------------------
# Con facet_wrap(scales = "free") el eje X puede quedar visualmente descentrado
# si un activo tiene valores extremos solo en una cola. Estas funciones fuerzan
# límites simétricos alrededor de cero por activo, manteniendo escalas libres.

limite_simetrico_hist = function(x) {
  x = as.numeric(x)
  x = x[is.finite(x)]
  if (length(x) == 0) return(1)
  m = max(abs(x), na.rm = TRUE)
  if (!is.finite(m) || m <= 0) return(1)

  paso = dplyr::case_when(
    m <= 2.5  ~ 0.5,
    m <= 5    ~ 1,
    m <= 15   ~ 5,
    m <= 40   ~ 10,
    m <= 200  ~ 50,
    TRUE      ~ 100
  )

  ceiling(m / paso) * paso
}

preparar_limites_histograma = function(datos_plot) {
  limites = datos_plot %>%
    filter(!is.na(Retorno), is.finite(Retorno)) %>%
    group_by(Activo) %>%
    summarise(Limite = limite_simetrico_hist(Retorno), .groups = "drop")

  limites = limites[rep(seq_len(nrow(limites)), each = 2), , drop = FALSE]
  limites$Signo = rep(c(-1, 1), times = nrow(limites) / 2)

  limites %>%
    mutate(
      Retorno = Signo * Limite,
      Frecuencia = 0
    )
}

guardar_grafico = function(grafico, nombre, ancho = 10, alto = 7, dpi = dpi_graficos) {
  ruta_png = file.path(dir_graficos, nombre)
  ruta_tiff = sub("\\.png$", ".tiff", ruta_png)
  ruta_pdf = sub("\\.png$", ".pdf", ruta_png)
  ruta_svg = sub("\\.png$", ".svg", ruta_png)

  # PNG: alta resolución en píxeles.
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggplot2::ggsave(filename = ruta_png, plot = grafico, width = ancho, height = alto,
                    units = "in", dpi = dpi, bg = color_fondo, limitsize = FALSE,
                    device = ragg::agg_png)
  } else {
    ggplot2::ggsave(filename = ruta_png, plot = grafico, width = ancho, height = alto,
                    units = "in", dpi = dpi, bg = color_fondo, limitsize = FALSE)
  }

  # TIFF: formato habitual para entrega académica/editorial a 600 dpi.
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggplot2::ggsave(filename = ruta_tiff, plot = grafico, width = ancho, height = alto,
                    units = "in", dpi = dpi, bg = color_fondo, limitsize = FALSE,
                    device = ragg::agg_tiff, compression = "lzw")
  } else {
    ggplot2::ggsave(filename = ruta_tiff, plot = grafico, width = ancho, height = alto,
                    units = "in", dpi = dpi, bg = color_fondo, limitsize = FALSE,
                    device = "tiff", compression = "lzw")
  }

  # PDF/SVG: formatos vectoriales, recomendables para insertar en Word/LaTeX sin pérdida.
  dispositivo_pdf = if (capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf
  ggplot2::ggsave(filename = ruta_pdf, plot = grafico, width = ancho, height = alto,
                  units = "in", bg = color_fondo, limitsize = FALSE,
                  device = dispositivo_pdf)

  if (requireNamespace("svglite", quietly = TRUE)) {
    ggplot2::ggsave(filename = ruta_svg, plot = grafico, width = ancho, height = alto,
                    units = "in", bg = color_fondo, limitsize = FALSE,
                    device = svglite::svglite)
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
# 3. LECTURA Y LIMPIEZA DE LOS CSV
###########################################################################

archivo_wti = resolver_archivo(archivo_wti, "WTI")
archivo_sp  = resolver_archivo(archivo_sp,  "S&P 500")
archivo_oro = resolver_archivo(archivo_oro, "Oro")
archivo_btc = resolver_archivo(archivo_btc, "Bitcoin")

wti = leer_investing(archivo_wti, "WTI")
sp  = leer_investing(archivo_sp,  "SP500")
oro = leer_investing(archivo_oro, "Oro")
btc = leer_investing(archivo_btc, "Bitcoin")

incidencias_no_positivas = bind_rows(
  obtener_no_positivos(wti, "WTI"),
  obtener_no_positivos(sp, "SP500"),
  obtener_no_positivos(oro, "Oro"),
  obtener_no_positivos(btc, "Bitcoin")
)

precios_wide = list(wti, sp, oro, btc) %>%
  Reduce(function(x, y) full_join(x, y, by = "Fecha"), .) %>%
  arrange(Fecha)

if (any(duplicated(precios_wide$Fecha))) {
  stop("Hay fechas duplicadas en la tabla unificada de precios. Revisa los CSV originales.")
}

###########################################################################
# 4. INFORME BÁSICO DE DISPONIBILIDAD
###########################################################################

fechas_disponibles = data.frame(
  Activo = c("WTI", "S&P 500", "Oro", "Bitcoin"),
  Archivo = c(archivo_wti, archivo_sp, archivo_oro, archivo_btc),
  Columna_fecha_detectada = c(attr(wti, "columna_fecha"), attr(sp, "columna_fecha"), attr(oro, "columna_fecha"), attr(btc, "columna_fecha")),
  Columna_precio_detectada = c(attr(wti, "columna_precio"), attr(sp, "columna_precio"), attr(oro, "columna_precio"), attr(btc, "columna_precio")),
  Fecha_inicio = c(min(wti$Fecha), min(sp$Fecha), min(oro$Fecha), min(btc$Fecha)),
  Fecha_fin = c(max(wti$Fecha), max(sp$Fecha), max(oro$Fecha), max(btc$Fecha)),
  Observaciones = c(nrow(wti), nrow(sp), nrow(oro), nrow(btc)),
  Precios_NA = c(sum(is.na(wti$WTI)), sum(is.na(sp$SP500)), sum(is.na(oro$Oro)), sum(is.na(btc$Bitcoin))),
  Precios_no_positivos_detectados = c(
    sum(incidencias_no_positivas$Activo == "WTI"),
    sum(incidencias_no_positivas$Activo == "SP500"),
    sum(incidencias_no_positivas$Activo == "Oro"),
    sum(incidencias_no_positivas$Activo == "Bitcoin")
  ),
  Precio_minimo_valido = c(min(wti$WTI, na.rm = TRUE), min(sp$SP500, na.rm = TRUE), min(oro$Oro, na.rm = TRUE), min(btc$Bitcoin, na.rm = TRUE)),
  Precio_maximo_valido = c(max(wti$WTI, na.rm = TRUE), max(sp$SP500, na.rm = TRUE), max(oro$Oro, na.rm = TRUE), max(btc$Bitcoin, na.rm = TRUE)),
  stringsAsFactors = FALSE
)

###########################################################################
# 5. CONSTRUCCIÓN DE LAS DOS MUESTRAS
###########################################################################

m1 = crear_muestra(
  precios_wide = precios_wide,
  activos = c("WTI", "SP500", "Oro"),
  fecha_inicio = fecha_inicio_m1,
  fecha_fin = fecha_fin_m1,
  nombre_muestra = "Muestra 1: WTI, S&P 500 y oro",
  incidencias_no_positivas = incidencias_no_positivas
)

m2 = crear_muestra(
  precios_wide = precios_wide,
  activos = c("WTI", "SP500", "Oro", "Bitcoin"),
  fecha_inicio = fecha_inicio_m2,
  fecha_fin = fecha_fin_m2,
  nombre_muestra = "Muestra 2: WTI, S&P 500, oro y Bitcoin",
  incidencias_no_positivas = incidencias_no_positivas
)

retornos_m1 = m1$retornos %>% mutate(Subperiodo = asignar_subperiodo_m1(Fecha))
retornos_m2 = m2$retornos %>% mutate(Subperiodo = asignar_subperiodo_m2(Fecha))

if (any(is.na(retornos_m1$Subperiodo))) stop("Hay observaciones de la muestra 1 sin subperiodo asignado.")
if (any(is.na(retornos_m2$Subperiodo))) stop("Hay observaciones de la muestra 2 sin subperiodo asignado.")

precios_m1 = m1$precios
precios_m2 = m2$precios

resumen_muestras = data.frame(
  Muestra = c("Muestra 1", "Muestra 2"),
  Activos = c("WTI, S&P 500, Oro", "WTI, S&P 500, Oro, Bitcoin"),
  Fecha_inicio_precios = c(m1$fecha_inicio_real_precios, m2$fecha_inicio_real_precios),
  Fecha_fin_precios = c(m1$fecha_fin_real_precios, m2$fecha_fin_real_precios),
  Fechas_en_rango = c(m1$n_rango, m2$n_rango),
  Fechas_comunes_precios = c(m1$n_fechas_comunes_precios, m2$n_fechas_comunes_precios),
  Fecha_inicio_retornos = c(m1$fecha_inicio_real_retornos, m2$fecha_inicio_real_retornos),
  Fecha_fin_retornos = c(m1$fecha_fin_real_retornos, m2$fecha_fin_real_retornos),
  Observaciones_retornos = c(m1$n_retornos, m2$n_retornos),
  Retornos_bloqueados_por_precio_no_positivo = c(length(m1$fechas_retorno_bloqueadas), length(m2$fechas_retorno_bloqueadas)),
  stringsAsFactors = FALSE
)

conteo_subperiodos_m1 = retornos_m1 %>% count(Subperiodo, name = "Observaciones_retornos")
conteo_subperiodos_m2 = retornos_m2 %>% count(Subperiodo, name = "Observaciones_retornos")

###########################################################################
# 6. DESCRIPTIVOS
###########################################################################

m1_larga = pasar_largo_retornos(retornos_m1)
m2_larga = pasar_largo_retornos(retornos_m2)

descriptivos_m1 = descriptivos_generales(m1_larga, por_subperiodo = FALSE)
descriptivos_m2 = descriptivos_generales(m2_larga, por_subperiodo = FALSE)
descriptivos_m1_sub = descriptivos_generales(m1_larga, por_subperiodo = TRUE)
descriptivos_m2_sub = descriptivos_generales(m2_larga, por_subperiodo = TRUE)

###########################################################################
# 7. CONTRASTES PRELIMINARES
###########################################################################

contrastes_m1 = crear_contrastes(precios_m1, retornos_m1, c("WTI", "SP500", "Oro"), "Muestra 1")
contrastes_m2 = crear_contrastes(precios_m2, retornos_m2, c("WTI", "SP500", "Oro", "Bitcoin"), "Muestra 2")
contrastes_total = bind_rows(contrastes_m1, contrastes_m2)

###########################################################################
# 8. CORRELACIONES SIMPLES
###########################################################################

correlaciones_m1 = correlaciones_largas(retornos_m1, "Muestra 1", por_subperiodo = FALSE)
correlaciones_m2 = correlaciones_largas(retornos_m2, "Muestra 2", por_subperiodo = FALSE)
correlaciones_m1_sub = correlaciones_largas(retornos_m1, "Muestra 1", por_subperiodo = TRUE)
correlaciones_m2_sub = correlaciones_largas(retornos_m2, "Muestra 2", por_subperiodo = TRUE)

###########################################################################
# 9. GRÁFICOS
###########################################################################

precios_m1_idx = normalizar_base100(precios_m1, c("WTI", "SP500", "Oro"))
precios_m2_idx = normalizar_base100(precios_m2, c("WTI", "SP500", "Oro", "Bitcoin"))

vol_m1 = volatilidad_movil(retornos_m1, ventana = 30) %>%
  filter(!is.na(Volatilidad), is.finite(Volatilidad))

vol_m2 = volatilidad_movil(retornos_m2, ventana = 30) %>%
  filter(!is.na(Volatilidad), is.finite(Volatilidad))

m1_larga_plot = m1_larga %>% filter(!is.na(Retorno), is.finite(Retorno))
m2_larga_plot = m2_larga %>% filter(!is.na(Retorno), is.finite(Retorno))


# Anotaciones de episodios para los gráficos temporales.
ann_prec_m1 = preparar_anotaciones_episodios(precios_m1_idx, episodios_m1, "Indice")
ann_prec_m2 = preparar_anotaciones_episodios(precios_m2_idx, episodios_m2, "Indice")
ann_ret_m1  = preparar_anotaciones_episodios(m1_larga_plot, episodios_m1, "Retorno")
ann_ret_m2  = preparar_anotaciones_episodios(m2_larga_plot, episodios_m2, "Retorno")
ann_vol_m1  = preparar_anotaciones_episodios(vol_m1, episodios_m1, "Volatilidad")
ann_vol_m2  = preparar_anotaciones_episodios(vol_m2, episodios_m2, "Volatilidad")

# Límites invisibles para centrar visualmente los histogramas en torno a cero.
lim_hist_m1 = preparar_limites_histograma(m1_larga_plot)
lim_hist_m2 = preparar_limites_histograma(m2_larga_plot)

g_prec_m1 = ggplot(precios_m1_idx, aes(x = Fecha, y = Indice, color = Activo)) +
  capas_bandas_episodios(ann_prec_m1) +
  geom_line(linewidth = 0.55, alpha = 0.95) +
  capas_etiquetas_episodios(ann_prec_m1) +
  facet_wrap(~ Activo, scales = "free_y", ncol = 1) +
  scale_color_manual(values = pal_activos, drop = FALSE) +
  escala_fecha_tfm() +
  labs(
    x = "Fecha",
    y = "Índice base 100"
  ) +
  guides(color = "none") +
  theme_tfm()

g_prec_m2 = ggplot(precios_m2_idx, aes(x = Fecha, y = Indice, color = Activo)) +
  capas_bandas_episodios(ann_prec_m2) +
  geom_line(linewidth = 0.55, alpha = 0.95) +
  capas_etiquetas_episodios(ann_prec_m2) +
  facet_wrap(~ Activo, scales = "free_y", ncol = 1) +
  scale_color_manual(values = pal_activos, drop = FALSE) +
  escala_fecha_tfm() +
  labs(
    x = "Fecha",
    y = "Índice base 100"
  ) +
  guides(color = "none") +
  theme_tfm()

g_ret_m1 = ggplot(m1_larga_plot, aes(x = Fecha, y = Retorno, color = Activo)) +
  capas_bandas_episodios(ann_ret_m1) +
  geom_hline(yintercept = 0, color = "#666A73", linewidth = 0.25) +
  geom_line(linewidth = 0.25, alpha = 0.80) +
  capas_etiquetas_episodios(ann_ret_m1) +
  facet_wrap(~ Activo, scales = "free_y", ncol = 1) +
  scale_color_manual(values = pal_activos, drop = FALSE) +
  escala_fecha_tfm() +
  labs(
    x = "Fecha",
    y = "Log-retorno diario (%)"
  ) +
  guides(color = "none") +
  theme_tfm()

g_ret_m2 = ggplot(m2_larga_plot, aes(x = Fecha, y = Retorno, color = Activo)) +
  capas_bandas_episodios(ann_ret_m2) +
  geom_hline(yintercept = 0, color = "#666A73", linewidth = 0.25) +
  geom_line(linewidth = 0.25, alpha = 0.80) +
  capas_etiquetas_episodios(ann_ret_m2) +
  facet_wrap(~ Activo, scales = "free_y", ncol = 1) +
  scale_color_manual(values = pal_activos, drop = FALSE) +
  escala_fecha_tfm() +
  labs(
    x = "Fecha",
    y = "Log-retorno diario (%)"
  ) +
  guides(color = "none") +
  theme_tfm()

g_vol_m1 = ggplot(vol_m1, aes(x = Fecha, y = Volatilidad, color = Activo)) +
  capas_bandas_episodios(ann_vol_m1) +
  geom_line(linewidth = 0.45, alpha = 0.95) +
  capas_etiquetas_episodios(ann_vol_m1) +
  facet_wrap(~ Activo, scales = "free_y", ncol = 1) +
  scale_color_manual(values = pal_activos, drop = FALSE) +
  escala_fecha_tfm() +
  labs(
    x = "Fecha",
    y = "Desviación típica móvil"
  ) +
  guides(color = "none") +
  theme_tfm()

g_vol_m2 = ggplot(vol_m2, aes(x = Fecha, y = Volatilidad, color = Activo)) +
  capas_bandas_episodios(ann_vol_m2) +
  geom_line(linewidth = 0.45, alpha = 0.95) +
  capas_etiquetas_episodios(ann_vol_m2) +
  facet_wrap(~ Activo, scales = "free_y", ncol = 1) +
  scale_color_manual(values = pal_activos, drop = FALSE) +
  escala_fecha_tfm() +
  labs(
    x = "Fecha",
    y = "Desviación típica móvil"
  ) +
  guides(color = "none") +
  theme_tfm()

g_hist_m1 = ggplot(m1_larga_plot, aes(x = Retorno, fill = Activo)) +
  geom_blank(data = lim_hist_m1, aes(x = Retorno, y = Frecuencia), inherit.aes = FALSE) +
  geom_vline(xintercept = 0, color = "#606773", linewidth = 0.22, linetype = "dashed", alpha = 0.75) +
  geom_histogram(bins = 80, alpha = 0.86, color = "white", linewidth = 0.10) +
  facet_wrap(~ Activo, scales = "free", ncol = 1) +
  scale_fill_manual(values = pal_activos, drop = FALSE) +
  scale_x_continuous(expand = expansion(mult = c(0.01, 0.01))) +
  labs(
    x = "Log-retorno diario (%)",
    y = "Frecuencia"
  ) +
  guides(fill = "none") +
  theme_tfm()

g_hist_m2 = ggplot(m2_larga_plot, aes(x = Retorno, fill = Activo)) +
  geom_blank(data = lim_hist_m2, aes(x = Retorno, y = Frecuencia), inherit.aes = FALSE) +
  geom_vline(xintercept = 0, color = "#606773", linewidth = 0.22, linetype = "dashed", alpha = 0.75) +
  geom_histogram(bins = 80, alpha = 0.86, color = "white", linewidth = 0.10) +
  facet_wrap(~ Activo, scales = "free", ncol = 2) +
  scale_fill_manual(values = pal_activos, drop = FALSE) +
  scale_x_continuous(expand = expansion(mult = c(0.01, 0.01))) +
  labs(
    x = "Log-retorno diario (%)",
    y = "Frecuencia"
  ) +
  guides(fill = "none") +
  theme_tfm()

nombres_graficos = c(
  "Precios normalizados Muestra 1", "Precios normalizados Muestra 2",
  "Log-retornos Muestra 1", "Log-retornos Muestra 2",
  "Volatilidad móvil Muestra 1", "Volatilidad móvil Muestra 2",
  "Histogramas Muestra 1", "Histogramas Muestra 2"
)

rutas_graficos = dplyr::bind_cols(
  data.frame(Grafico = nombres_graficos, stringsAsFactors = FALSE),
  dplyr::bind_rows(
    guardar_grafico(g_prec_m1, "01_precios_normalizados_muestra1.png", ancho = 11, alto = 8.2),
    guardar_grafico(g_prec_m2, "02_precios_normalizados_muestra2.png", ancho = 11, alto = 9.2),
    guardar_grafico(g_ret_m1, "03_log_retornos_muestra1.png", ancho = 11, alto = 8.2),
    guardar_grafico(g_ret_m2, "04_log_retornos_muestra2.png", ancho = 11, alto = 9.2),
    guardar_grafico(g_vol_m1, "05_volatilidad_movil_muestra1.png", ancho = 11, alto = 8.2),
    guardar_grafico(g_vol_m2, "06_volatilidad_movil_muestra2.png", ancho = 11, alto = 9.2),
    guardar_grafico(g_hist_m1, "07_histogramas_muestra1.png", ancho = 10.5, alto = 8.0),
    guardar_grafico(g_hist_m2, "08_histogramas_muestra2.png", ancho = 11, alto = 7.4)
  )
)

###########################################################################
# 10. EXPORTACIÓN
###########################################################################

write.csv(precios_wide, file.path(dir_salida, "precios_wide_completo.csv"), row.names = FALSE)
write.csv(precios_m1, file.path(dir_salida, "precios_muestra1.csv"), row.names = FALSE)
write.csv(precios_m2, file.path(dir_salida, "precios_muestra2.csv"), row.names = FALSE)
write.csv(retornos_m1, file.path(dir_salida, "retornos_muestra1.csv"), row.names = FALSE)
write.csv(retornos_m2, file.path(dir_salida, "retornos_muestra2.csv"), row.names = FALSE)

openxlsx::write.xlsx(
  list(
    "Fechas_disponibles" = fechas_disponibles,
    "Incidencias_no_positivas" = incidencias_no_positivas,
    "Resumen_muestras" = resumen_muestras,
    "Conteo_subperiodos_M1" = conteo_subperiodos_m1,
    "Conteo_subperiodos_M2" = conteo_subperiodos_m2,
    "Descriptivos_M1" = descriptivos_m1,
    "Descriptivos_M2" = descriptivos_m2,
    "Descriptivos_M1_subperiodos" = descriptivos_m1_sub,
    "Descriptivos_M2_subperiodos" = descriptivos_m2_sub,
    "Contrastes" = contrastes_total,
    "Correlaciones_M1" = correlaciones_m1,
    "Correlaciones_M2" = correlaciones_m2,
    "Correlaciones_M1_sub" = correlaciones_m1_sub,
    "Correlaciones_M2_sub" = correlaciones_m2_sub,
    "Graficos" = rutas_graficos
  ),
  file = file.path(dir_salida, "Tablas_punto6_TFM.xlsx"),
  overwrite = TRUE
)

###########################################################################
# 11. INFORME DE VALIDACIÓN
###########################################################################

sink(file.path(dir_salida, "validacion_punto6.txt"))
cat("VALIDACIÓN DEL SCRIPT DEL PUNTO 6\n")
cat("==================================\n\n")
cat("Carpeta de trabajo:\n")
cat(getwd(), "\n\n")

cat("Archivos utilizados:\n")
print(fechas_disponibles)
cat("\n")

cat("Incidencias de precios no positivos:\n")
print(incidencias_no_positivas)
cat("\n")

cat("Resumen de muestras:\n")
print(resumen_muestras)
cat("\n")

cat("Conteo de subperiodos - Muestra 1:\n")
print(conteo_subperiodos_m1)
cat("\n")

cat("Conteo de subperiodos - Muestra 2:\n")
print(conteo_subperiodos_m2)
cat("\n")

cat("Duplicados en precios_wide: ", any(duplicated(precios_wide$Fecha)), "\n")
cat("Duplicados en precios_m1: ", any(duplicated(precios_m1$Fecha)), "\n")
cat("Duplicados en precios_m2: ", any(duplicated(precios_m2$Fecha)), "\n")
cat("Duplicados en retornos_m1: ", any(duplicated(retornos_m1$Fecha)), "\n")
cat("Duplicados en retornos_m2: ", any(duplicated(retornos_m2$Fecha)), "\n\n")

cat("Fechas de retorno bloqueadas por precio no positivo - Muestra 1:\n")
print(m1$fechas_retorno_bloqueadas)
cat("Fechas de retorno bloqueadas por precio no positivo - Muestra 2:\n")
print(m2$fechas_retorno_bloqueadas)
cat("\n")

cat("Contrastes preliminares:\n")
print(contrastes_total)
cat("\n")

cat("Archivos generados:\n")
cat("Excel de tablas: ", file.path(dir_salida, "Tablas_punto6_TFM.xlsx"), "\n")
cat("CSV precios muestra 1: ", file.path(dir_salida, "precios_muestra1.csv"), "\n")
cat("CSV precios muestra 2: ", file.path(dir_salida, "precios_muestra2.csv"), "\n")
cat("CSV retornos muestra 1: ", file.path(dir_salida, "retornos_muestra1.csv"), "\n")
cat("CSV retornos muestra 2: ", file.path(dir_salida, "retornos_muestra2.csv"), "\n")
cat("Carpeta de gráficos: ", dir_graficos, "\n")
sink()

###########################################################################
# 12. MENSAJE FINAL EN CONSOLA
###########################################################################

cat("\nProceso terminado correctamente.\n")
cat("Revisa la carpeta: ", normalizePath(dir_salida), "\n")
cat("Archivo principal de tablas: ", normalizePath(file.path(dir_salida, "Tablas_punto6_TFM.xlsx")), "\n")
cat("Archivo de validación: ", normalizePath(file.path(dir_salida, "validacion_punto6.txt")), "\n")
cat("\nResumen de muestras:\n")
print(resumen_muestras)
cat("\nIncidencias de precios no positivos detectadas:\n")
print(incidencias_no_positivas)


