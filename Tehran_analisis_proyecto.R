# Precios de vivienda en Teherán | ESTG1037 · Estadística II

# Importación del CSV
nombre_csv <- "1_TehranHouse(in).csv"
ruta_csv <- file.path(getwd(), nombre_csv)

if (!file.exists(ruta_csv)) {
  url_kaggle <- paste0(
    "https://www.kaggle.com/api/v1/datasets/download/",
    "valakhorasani/tehran-house-prices-dataset"
  )
  archivo_zip <- tempfile(fileext = ".zip")

  descarga_correcta <- tryCatch({
    download.file(url_kaggle, archivo_zip, mode = "wb", quiet = FALSE)
    file.exists(archivo_zip) && file.info(archivo_zip)$size > 0
  }, error = function(e) FALSE, warning = function(e) FALSE)

  if (descarga_correcta) {
    archivos_zip <- tryCatch(
      unzip(archivo_zip, list = TRUE)$Name,
      error = function(e) character(0)
    )
    csv_zip <- archivos_zip[grepl("\\.csv$", archivos_zip, ignore.case = TRUE)]

    if (length(csv_zip) > 0) {
      unzip(archivo_zip, files = csv_zip[1], exdir = getwd())
      ruta_descargada <- file.path(getwd(), csv_zip[1])
      if (file.exists(ruta_descargada)) {
        ruta_csv <- ruta_descargada
      }
    }
  }
}

if (!file.exists(ruta_csv)) {
  if (interactive()) {
    ruta_csv <- file.choose()
  } else {
    stop("No fue posible obtener el archivo CSV.")
  }
}

lineas <- readLines(ruta_csv, encoding = "UTF-8", warn = FALSE)
encabezado <- trimws(strsplit(lineas[1], ",", fixed = TRUE)[[1]])
filas_raw <- strsplit(lineas[-1], ",", fixed = TRUE)
numero_campos_original <- lengths(filas_raw)

reparar_fila <- function(campos) {
  campos <- trimws(campos)
  campos <- gsub('^"|"$', "", campos)
  n <- length(campos)

  if (n < 8) {
    return(rep(NA_character_, 8))
  }

  area <- paste0(campos[seq_len(n - 7)], collapse = "")
  c(area, campos[(n - 6):n])
}

matriz <- t(vapply(filas_raw, reparar_fila, character(8)))
colnames(matriz) <- encabezado
datos_originales <- as.data.frame(matriz, stringsAsFactors = FALSE,
                                  check.names = FALSE)

datos_originales$id_fila_original <- seq_len(nrow(datos_originales))

filas_reconstruidas <- which(numero_campos_original != 8)

datos <- datos_originales

variables_numericas <- c("Area", "Room", "Price", "Price(USD)")
datos[variables_numericas] <- lapply(
  datos[variables_numericas],
  function(x) suppressWarnings(as.numeric(trimws(x)))
)

convertir_logica <- function(x) {
  x <- trimws(x)
  resultado <- rep(NA, length(x))
  resultado[tolower(x) == "true"] <- TRUE
  resultado[tolower(x) == "false"] <- FALSE
  resultado
}

variables_logicas <- c("Parking", "Warehouse", "Elevator")
datos[variables_logicas] <- lapply(datos[variables_logicas], convertir_logica)

datos$Address <- trimws(datos$Address)
datos$Address[datos$Address == ""] <- NA_character_

#Calidad de los datos
cat("\n--- DIMENSIONES ---\n")
cat("Observaciones:", nrow(datos), "\n")
cat("Variables originales:", length(encabezado), "\n")

cat("\n--- NOMBRES Y TIPOS ---\n")
str(datos)

cat("\n--- FILAS RECONSTRUIDAS AL IMPORTAR ---\n")
cat("Cantidad:", length(filas_reconstruidas), "\n")
print(filas_reconstruidas)
if (length(filas_reconstruidas) > 0) {
  print(datos[filas_reconstruidas,
              c("id_fila_original", "Area", "Room", "Address",
                "Price", "Price(USD)")])
}

faltantes <- data.frame(
  variable = names(datos),
  cantidad = vapply(datos, function(x) sum(is.na(x)), integer(1)),
  porcentaje = round(
    100 * vapply(datos, function(x) mean(is.na(x)), numeric(1)), 2
  ),
  row.names = NULL
)

cat("\n--- VALORES AUSENTES ---\n")
print(faltantes)

# Dos anuncios con los mismos atributos pueden corresponder a viviendas distintas.
columnas_originales <- encabezado
duplicada_adicional <- duplicated(datos[columnas_originales])
pertenece_grupo_duplicado <-
  duplicated(datos[columnas_originales]) |
  duplicated(datos[columnas_originales], fromLast = TRUE)

cat("\n--- DUPLICADOS ---\n")
cat("Filas duplicadas adicionales:", sum(duplicada_adicional), "\n")
cat("Filas que pertenecen a algun grupo repetido:",
    sum(pertenece_grupo_duplicado), "\n")

datos$duplicada_adicional <- duplicada_adicional
datos$pertenece_grupo_duplicado <- pertenece_grupo_duplicado

cat("\n--- NIVELES DE VARIABLES CATEGORICAS ---\n")
for (v in variables_logicas) {
  cat("\n", v, ":\n", sep = "")
  print(table(datos[[v]], useNA = "ifany"))
}

cat("\n--- DIRECCIONES ---\n")
cat("Categorias distintas:", length(unique(na.omit(datos$Address))), "\n")
print(head(sort(table(datos$Address), decreasing = TRUE), 15))

cat("\n--- RESUMEN NUMERICO PRELIMINAR ---\n")
print(summary(datos[variables_numericas]))

datos$alerta_area_no_positiva <- is.na(datos$Area) | datos$Area <= 0
datos$alerta_area_extrema <- !is.na(datos$Area) & datos$Area > 1000
datos$alerta_precio_no_positivo <-
  is.na(datos[["Price(USD)"]]) | datos[["Price(USD)"]] <= 0

cat("\n--- ALERTAS PARA REVISION MANUAL ---\n")
cat("Area no positiva o no numerica:", sum(datos$alerta_area_no_positiva), "\n")
cat("Area superior a 1.000 m2:", sum(datos$alerta_area_extrema), "\n")
cat("Price(USD) no positivo o no numerico:",
    sum(datos$alerta_precio_no_positivo), "\n")

print(datos[datos$alerta_area_no_positiva | datos$alerta_area_extrema,
            c("id_fila_original", "Area", "Room", "Parking", "Address",
              "Price", "Price(USD)")])

cat("\n--- RELACION ENTRE PRICE Y PRICE(USD) ---\n")
print(cor(datos$Price, datos[["Price(USD)"]], use = "complete.obs"))
print(summary(datos$Price / datos[["Price(USD)"]]))

cat("\nLa importacion y la revision inicial finalizaron correctamente.\n")

#Depuración

if (!exists("datos")) {
  stop(paste(
    "No existe el objeto 'datos'.",
    "Ejecute primero 01_exploracion_calidad_tehran.R y luego este script."
  ))
}

columnas_necesarias <- c(
  "Area", "Room", "Parking", "Warehouse", "Elevator",
  "Address", "Price", "Price(USD)", "id_fila_original"
)

if (!all(columnas_necesarias %in% names(datos))) {
  stop("El objeto 'datos' no contiene todas las variables esperadas.")
}

datos_revision <- datos

# Se conservan las filas sin dirección porque los modelos no usan Address.

ids_area_imposible <- c(571L, 710L, 1605L, 2803L)

datos_revision$decision_calidad <- "Conservar"
datos_revision$motivo_decision <- NA_character_

es_area_imposible <- datos_revision$id_fila_original %in% ids_area_imposible

datos_revision$decision_calidad[es_area_imposible] <-
  "Excluir del conjunto analitico"
datos_revision$motivo_decision[es_area_imposible] <- paste(
  "Area incompatible con metros cuadrados;",
  "el valor correcto no puede recuperarse del archivo fuente"
)

ids_area_extrema_conservada <- c(808L, 2172L)
es_area_extrema_conservada <-
  datos_revision$id_fila_original %in% ids_area_extrema_conservada

datos_revision$motivo_decision[es_area_extrema_conservada] <- paste(
  "Area extrema conservada provisionalmente;",
  "se evaluara su influencia en la RLM"
)

es_address_ausente <- is.na(datos_revision$Address)
datos_revision$motivo_decision[
  es_address_ausente & is.na(datos_revision$motivo_decision)
] <- paste(
  "Address ausente conservado;",
  "la variable no interviene en el modelo preliminar"
)

es_repetida <- datos_revision$pertenece_grupo_duplicado
datos_revision$motivo_decision[
  es_repetida & is.na(datos_revision$motivo_decision)
] <- paste(
  "Registro repetido conservado;",
  "no existe identificador para confirmar duplicacion administrativa"
)

datos_revision$motivo_decision[
  es_repetida & es_address_ausente & !es_area_imposible
] <- paste(
  "Address ausente y registro repetido conservados;",
  "Address no interviene en el modelo y no hay identificador unico"
)

datos_depurados <- datos_revision[!es_area_imposible, , drop = FALSE]
rownames(datos_depurados) <- NULL

datos_depurados$Parking <- factor(
  datos_depurados$Parking,
  levels = c(FALSE, TRUE),
  labels = c("Sin estacionamiento", "Con estacionamiento")
)

datos_depurados$Warehouse <- factor(
  datos_depurados$Warehouse,
  levels = c(FALSE, TRUE),
  labels = c("Sin bodega", "Con bodega")
)

datos_depurados$Elevator <- factor(
  datos_depurados$Elevator,
  levels = c(FALSE, TRUE),
  labels = c("Sin ascensor", "Con ascensor")
)

datos_depurados$area_extrema_conservada <-
  datos_depurados$id_fila_original %in% ids_area_extrema_conservada

# Registro de exclusiones
bitacora_exclusiones <- datos_revision[
  es_area_imposible,
  c(
    "id_fila_original", "Area", "Room", "Parking", "Warehouse",
    "Elevator", "Address", "Price", "Price(USD)",
    "decision_calidad", "motivo_decision"
  ),
  drop = FALSE
]

cat("\n--- RESULTADO DE LA DEPURACION ---\n")
cat("Filas originales:", nrow(datos_revision), "\n")
cat("Filas excluidas por Area imposible:", nrow(bitacora_exclusiones), "\n")
cat("Filas del conjunto analitico:", nrow(datos_depurados), "\n")

cat("\n--- REGISTROS EXCLUIDOS ---\n")
print(bitacora_exclusiones)

cat("\n--- AREAS EXTREMAS CONSERVADAS ---\n")
print(datos_depurados[
  datos_depurados$area_extrema_conservada,
  c("id_fila_original", "Area", "Room", "Parking", "Address", "Price(USD)")
])

cat("\n--- FALTANTES EN EL CONJUNTO ANALITICO ---\n")
print(colSums(is.na(datos_depurados)))

cat("\n--- RESUMEN DE AREA DESPUES DE EXCLUIR ERRORES IMPOSIBLES ---\n")
print(summary(datos_depurados$Area))

cat("\n--- NIVELES Y CATEGORIA DE REFERENCIA ---\n")
cat("Parking:\n")
print(levels(datos_depurados$Parking))
cat("Warehouse:\n")
print(levels(datos_depurados$Warehouse))
cat("Elevator:\n")
print(levels(datos_depurados$Elevator))

stopifnot(nrow(datos_revision) == 3479L)
stopifnot(nrow(bitacora_exclusiones) == 4L)
stopifnot(nrow(datos_depurados) == 3475L)
stopifnot(!any(datos_depurados$id_fila_original %in% ids_area_imposible))
stopifnot(all(ids_area_extrema_conservada %in%
              datos_depurados$id_fila_original))

if (!exists("ruta_csv")) {
  stop("No se encontro 'ruta_csv'; ejecute primero el script de la etapa 1.")
}

carpeta_salida <- file.path(dirname(ruta_csv), "resultados")
dir.create(carpeta_salida, recursive = TRUE, showWarnings = FALSE)

ruta_datos_depurados <- file.path(
  carpeta_salida, "tehran_datos_depurados.csv"
)
ruta_bitacora <- file.path(
  carpeta_salida, "tehran_bitacora_exclusiones.csv"
)

write.csv(
  datos_depurados,
  ruta_datos_depurados,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  bitacora_exclusiones,
  ruta_bitacora,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\n--- ARCHIVOS GENERADOS ---\n")
cat(normalizePath(ruta_datos_depurados, winslash = "/"), "\n")
cat(normalizePath(ruta_bitacora, winslash = "/"), "\n")
cat("\nLa depuracion documentada finalizo correctamente.\n")

#Estadística descriptiva

if (!exists("datos_depurados")) {
  stop(paste(
    "No existe el objeto 'datos_depurados'.",
    "Ejecute primero los scripts 01 y 02, en ese orden."
  ))
}

if (!exists("ruta_csv")) {
  stop("No se encontro 'ruta_csv'; ejecute primero el script 01.")
}

options(scipen = 999)

carpeta_salida <- file.path(dirname(ruta_csv), "resultados")
carpeta_descriptivo <- file.path(carpeta_salida, "analisis_descriptivo")
dir.create(carpeta_descriptivo, recursive = TRUE, showWarnings = FALSE)

datos_desc <- datos_depurados

datos_desc$Precio_miles_USD <- datos_desc[["Price(USD)"]] / 1000

resumen_variable <- function(x, nombre, unidad) {
  x_valido <- x[!is.na(x)]
  media <- mean(x_valido)
  desviacion <- sd(x_valido)

  data.frame(
    Variable = nombre,
    Unidad = unidad,
    N_validos = length(x_valido),
    Faltantes = sum(is.na(x)),
    Media = media,
    Mediana = median(x_valido),
    Desviacion_estandar = desviacion,
    Coeficiente_variacion_porcentaje = 100 * desviacion / media,
    Q1 = unname(quantile(x_valido, 0.25)),
    Q3 = unname(quantile(x_valido, 0.75)),
    Minimo = min(x_valido),
    Maximo = max(x_valido),
    row.names = NULL,
    check.names = FALSE
  )
}

tabla_descriptiva <- rbind(
  resumen_variable(datos_desc[["Price(USD)"]], "Price(USD)", "USD"),
  resumen_variable(datos_desc$Area, "Area", "m2"),
  resumen_variable(datos_desc$Room, "Room", "habitaciones")
)

cat("\n--- MEDIDAS DESCRIPTIVAS CUANTITATIVAS ---\n")
print(tabla_descriptiva, digits = 6)

write.csv(
  tabla_descriptiva,
  file.path(carpeta_descriptivo, "tabla_descriptiva_cuantitativas.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

frecuencia_parking <- as.data.frame(table(datos_desc$Parking, useNA = "ifany"))
names(frecuencia_parking) <- c("Parking", "Frecuencia_absoluta")
frecuencia_parking$Frecuencia_relativa <-
  frecuencia_parking$Frecuencia_absoluta / sum(frecuencia_parking$Frecuencia_absoluta)
frecuencia_parking$Porcentaje <- 100 * frecuencia_parking$Frecuencia_relativa

cat("\n--- DISTRIBUCION DE PARKING ---\n")
print(frecuencia_parking, digits = 6)

write.csv(
  frecuencia_parking,
  file.path(carpeta_descriptivo, "frecuencias_parking.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Correlaciones
cuantitativas <- datos_desc[c("Price(USD)", "Area", "Room")]
matriz_correlaciones <- cor(cuantitativas, use = "complete.obs", method = "pearson")

cat("\n--- MATRIZ DE CORRELACIONES DE PEARSON ---\n")
print(round(matriz_correlaciones, 4))

write.csv(
  matriz_correlaciones,
  file.path(carpeta_descriptivo, "matriz_correlaciones_pearson.csv"),
  row.names = TRUE,
  fileEncoding = "UTF-8"
)

resumen_por_grupo <- do.call(
  rbind,
  lapply(levels(datos_desc$Parking), function(nivel) {
    valores <- datos_desc[["Price(USD)"]][datos_desc$Parking == nivel]
    salida <- resumen_variable(valores, "Price(USD)", "USD")
    salida$Parking <- nivel
    salida
  })
)

resumen_por_grupo <- resumen_por_grupo[c(
  "Parking", "Variable", "Unidad", "N_validos", "Faltantes", "Media",
  "Mediana", "Desviacion_estandar", "Coeficiente_variacion_porcentaje",
  "Q1", "Q3", "Minimo", "Maximo"
)]
rownames(resumen_por_grupo) <- NULL

cat("\n--- PRICE(USD) SEGUN PARKING ---\n")
print(resumen_por_grupo, digits = 6)

write.csv(
  resumen_por_grupo,
  file.path(carpeta_descriptivo, "precio_segun_parking.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Superficies extremas
datos_sin_areas_extremas <- datos_desc[!datos_desc$area_extrema_conservada, ]

comparacion_extremos <- data.frame(
  Escenario = c(
    "Con Area 1000 y 3600",
    "Sin Area 1000 y 3600"
  ),
  N = c(nrow(datos_desc), nrow(datos_sin_areas_extremas)),
  Media_Area = c(mean(datos_desc$Area), mean(datos_sin_areas_extremas$Area)),
  Mediana_Area = c(median(datos_desc$Area), median(datos_sin_areas_extremas$Area)),
  DE_Area = c(sd(datos_desc$Area), sd(datos_sin_areas_extremas$Area)),
  Cor_Precio_Area = c(
    cor(datos_desc[["Price(USD)"]], datos_desc$Area),
    cor(datos_sin_areas_extremas[["Price(USD)"]],
        datos_sin_areas_extremas$Area)
  ),
  row.names = NULL
)

cat("\n--- INFLUENCIA DESCRIPTIVA DE AREA 1000 Y 3600 ---\n")
print(comparacion_extremos, digits = 6)

write.csv(
  comparacion_extremos,
  file.path(carpeta_descriptivo, "comparacion_areas_extremas.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

#Gráficos descriptivos
abrir_png <- function(nombre, ancho = 1600, alto = 1000) {
  png(
    filename = file.path(carpeta_descriptivo, nombre),
    width = ancho,
    height = alto,
    res = 150
  )
  par(mar = c(5, 5, 4, 2) + 0.1, las = 1)
}

color_principal <- "#2F6690"
color_secundario <- "#D98C3F"
color_suave <- "#A9C5DA"

abrir_png("01_histograma_precio_usd.png")
hist(
  datos_desc$Precio_miles_USD,
  breaks = "FD",
  col = color_suave,
  border = "white",
  main = "Distribucion del precio de las viviendas",
  xlab = "Precio (miles de USD)",
  ylab = "Frecuencia"
)
abline(v = median(datos_desc$Precio_miles_USD),
       col = color_secundario, lwd = 3, lty = 2)
legend("topright", "Mediana", col = color_secundario, lwd = 3, lty = 2,
       bty = "n")
dev.off()

abrir_png("02_caja_precio_usd.png")
boxplot(
  datos_desc$Precio_miles_USD,
  horizontal = TRUE,
  col = color_suave,
  main = "Diagrama de caja del precio",
  xlab = "Precio (miles de USD)"
)
dev.off()

abrir_png("03_histograma_area.png")
hist(
  datos_sin_areas_extremas$Area,
  breaks = "FD",
  col = color_suave,
  border = "white",
  main = "Distribucion de la superficie sin dos valores extremos",
  xlab = "Area (m2)",
  ylab = "Frecuencia"
)
abline(v = median(datos_sin_areas_extremas$Area),
       col = color_secundario, lwd = 3, lty = 2)
legend("topright", "Mediana", col = color_secundario, lwd = 3, lty = 2,
       bty = "n")
dev.off()

abrir_png("04_caja_area.png")
boxplot(
  datos_desc$Area,
  horizontal = TRUE,
  col = color_suave,
  main = "Diagrama de caja de la superficie",
  xlab = "Area (m2)"
)
dev.off()

abrir_png("05_frecuencias_room.png")
frecuencia_room <- table(datos_desc$Room)
barplot(
  frecuencia_room,
  col = color_principal,
  border = NA,
  main = "Numero de habitaciones",
  xlab = "Habitaciones",
  ylab = "Frecuencia"
)
dev.off()

abrir_png("06_frecuencias_parking.png")
barplot(
  table(datos_desc$Parking),
  col = c(color_secundario, color_principal),
  border = NA,
  main = "Disponibilidad de estacionamiento",
  xlab = "Categoria",
  ylab = "Frecuencia"
)
dev.off()

abrir_png("07_dispersion_precio_area.png")
plot(
  datos_desc$Area,
  datos_desc$Precio_miles_USD,
  pch = 16,
  col = grDevices::adjustcolor(color_principal, alpha.f = 0.35),
  main = "Precio y superficie de la vivienda",
  xlab = "Area (m2)",
  ylab = "Precio (miles de USD)"
)
abline(lm(Precio_miles_USD ~ Area, data = datos_desc),
       col = color_secundario, lwd = 3)
points(
  datos_desc$Area[datos_desc$area_extrema_conservada],
  datos_desc$Precio_miles_USD[datos_desc$area_extrema_conservada],
  pch = 19,
  col = "#B22222",
  cex = 1.3
)
legend(
  "topright",
  c("Observaciones", "Recta descriptiva", "Areas extremas conservadas"),
  col = c(color_principal, color_secundario, "#B22222"),
  pch = c(16, NA, 19),
  lty = c(NA, 1, NA),
  lwd = c(NA, 3, NA),
  bty = "n"
)
dev.off()

abrir_png("08_dispersion_precio_room.png")
stripchart(
  Precio_miles_USD ~ Room,
  data = datos_desc,
  vertical = TRUE,
  method = "jitter",
  jitter = 0.18,
  pch = 16,
  col = grDevices::adjustcolor(color_principal, alpha.f = 0.30),
  main = "Precio segun numero de habitaciones",
  xlab = "Habitaciones",
  ylab = "Precio (miles de USD)"
)
dev.off()

abrir_png("09_caja_precio_parking.png")
boxplot(
  Precio_miles_USD ~ Parking,
  data = datos_desc,
  col = c(color_secundario, color_principal),
  main = "Precio segun disponibilidad de estacionamiento",
  xlab = "Parking",
  ylab = "Precio (miles de USD)"
)
dev.off()

abrir_png("10_dispersion_precio_area_sin_extremos.png")
plot(
  datos_sin_areas_extremas$Area,
  datos_sin_areas_extremas$Precio_miles_USD,
  pch = 16,
  col = grDevices::adjustcolor(color_principal, alpha.f = 0.35),
  main = "Precio y superficie, vista sin Area 1000 y 3600",
  xlab = "Area (m2)",
  ylab = "Precio (miles de USD)"
)
abline(lm(Precio_miles_USD ~ Area, data = datos_sin_areas_extremas),
       col = color_secundario, lwd = 3)
dev.off()

archivos_esperados <- c(
  "tabla_descriptiva_cuantitativas.csv",
  "frecuencias_parking.csv",
  "matriz_correlaciones_pearson.csv",
  "precio_segun_parking.csv",
  "comparacion_areas_extremas.csv",
  sprintf("%02d_%s.png", 1:10, c(
    "histograma_precio_usd", "caja_precio_usd", "histograma_area",
    "caja_area", "frecuencias_room", "frecuencias_parking",
    "dispersion_precio_area", "dispersion_precio_room",
    "caja_precio_parking", "dispersion_precio_area_sin_extremos"
  ))
)

rutas_esperadas <- file.path(carpeta_descriptivo, archivos_esperados)
stopifnot(all(file.exists(rutas_esperadas)))

cat("\n--- ARCHIVOS DEL ANALISIS DESCRIPTIVO ---\n")
cat(normalizePath(carpeta_descriptivo, winslash = "/"), "\n")
cat("Tablas generadas: 5\n")
cat("Graficos generados: 10\n")
cat("\nEl analisis descriptivo finalizo correctamente.\n")

# Panel de gráficos de RStudio
if (interactive()) {
  configuracion_original <- par(no.readonly = TRUE)

  par(mfrow = c(2, 2), mar = c(4.2, 4.2, 3.2, 1.2), las = 1)
  hist(
    datos_desc$Precio_miles_USD,
    breaks = "FD", col = color_suave, border = "white",
    main = "Distribucion del precio",
    xlab = "Precio (miles de USD)", ylab = "Frecuencia"
  )
  boxplot(
    datos_desc$Precio_miles_USD,
    horizontal = TRUE, col = color_suave,
    main = "Caja del precio", xlab = "Precio (miles de USD)"
  )
  hist(
    datos_sin_areas_extremas$Area,
    breaks = "FD", col = color_suave, border = "white",
    main = "Area sin dos extremos",
    xlab = "Area (m2)", ylab = "Frecuencia"
  )
  boxplot(
    datos_desc$Area,
    horizontal = TRUE, col = color_suave,
    main = "Caja del area", xlab = "Area (m2)"
  )

  par(mfrow = c(2, 2), mar = c(4.2, 4.2, 3.2, 1.2), las = 1)
  barplot(
    table(datos_desc$Room),
    col = color_principal, border = NA,
    main = "Numero de habitaciones",
    xlab = "Habitaciones", ylab = "Frecuencia"
  )
  barplot(
    table(datos_desc$Parking),
    col = c(color_secundario, color_principal), border = NA,
    main = "Disponibilidad de estacionamiento",
    xlab = "Categoria", ylab = "Frecuencia",
    cex.names = 0.8
  )
  plot(
    datos_desc$Area, datos_desc$Precio_miles_USD,
    pch = 16,
    col = grDevices::adjustcolor(color_principal, alpha.f = 0.30),
    main = "Precio y superficie",
    xlab = "Area (m2)", ylab = "Precio (miles de USD)"
  )
  abline(lm(Precio_miles_USD ~ Area, data = datos_desc),
         col = color_secundario, lwd = 2)
  stripchart(
    Precio_miles_USD ~ Room,
    data = datos_desc, vertical = TRUE, method = "jitter",
    jitter = 0.18, pch = 16,
    col = grDevices::adjustcolor(color_principal, alpha.f = 0.25),
    main = "Precio y habitaciones",
    xlab = "Habitaciones", ylab = "Precio (miles de USD)"
  )

  par(mfrow = c(1, 2), mar = c(5, 4.5, 3.2, 1.2), las = 1)
  boxplot(
    Precio_miles_USD ~ Parking,
    data = datos_desc,
    col = c(color_secundario, color_principal),
    main = "Precio segun estacionamiento",
    xlab = "Parking", ylab = "Precio (miles de USD)",
    cex.axis = 0.8
  )
  plot(
    datos_sin_areas_extremas$Area,
    datos_sin_areas_extremas$Precio_miles_USD,
    pch = 16,
    col = grDevices::adjustcolor(color_principal, alpha.f = 0.30),
    main = "Precio y area sin extremos",
    xlab = "Area (m2)", ylab = "Precio (miles de USD)"
  )
  abline(lm(Precio_miles_USD ~ Area, data = datos_sin_areas_extremas),
         col = color_secundario, lwd = 2)

  par(configuracion_original)

  cat(paste(
    "\nLos graficos tambien estan disponibles en el panel Plots.",
    "Use las flechas Previous Plot y Next Plot para cambiar de pagina,",
    "o Zoom para ampliarlos.\n"
  ))
}

#Regresión lineal múltiple

options(scipen = 999)
alpha <- 0.05

if (!exists("datos_depurados")) {
  stop("Ejecute primero 01_exploracion_calidad_tehran.R y 02_depuracion_tehran.R")
}

datos <- datos_depurados
datos <- datos[datos$Area > 0 & datos[["Price(USD)"]] > 0, ]

datos_modelo <- datos[!datos$Area %in% c(1000, 3600), ]
datos_modelo$Parking <- factor(
  datos_modelo$Parking,
  levels = c("Sin estacionamiento", "Con estacionamiento")
)

carpeta_clase <- file.path(dirname(ruta_csv), "resultados", "analisis_inferencial")
dir.create(carpeta_clase, recursive = TRUE, showWarnings = FALSE)

decision <- function(p) ifelse(p < alpha, "Rechazar H0", "No rechazar H0")

# Los modelos pares excluyen las superficies de 1.000 y 3.600 m².

M1 <- lm(`Price(USD)` ~ Area + Room + Parking, data = datos)
M2 <- lm(`Price(USD)` ~ Area + Room + Parking, data = datos_modelo)
M3 <- lm(log(`Price(USD)`) ~ Area + Room + Parking, data = datos)
M4 <- lm(log(`Price(USD)`) ~ Area + Room + Parking, data = datos_modelo)
M5 <- lm(log(`Price(USD)`) ~ log(Area) + Room + Parking, data = datos)
M6 <- lm(log(`Price(USD)`) ~ log(Area) + Room + Parking, data = datos_modelo)

modelos_seleccion <- list(M1 = M1, M2 = M2, M3 = M3, M4 = M4, M5 = M5, M6 = M6)
descripcion_modelos <- c(
  "Precio y Area originales; con extremos",
  "Precio y Area originales; sin extremos",
  "log(Precio) y Area original; con extremos",
  "log(Precio) y Area original; sin extremos",
  "log(Precio) y log(Area); con extremos",
  "log(Precio) y log(Area); sin extremos"
)

comparacion_seis_modelos <- data.frame(
  Modelo = names(modelos_seleccion),
  Descripcion = descripcion_modelos,
  N = vapply(modelos_seleccion, nobs, numeric(1)),
  R2_ajustado = vapply(
    modelos_seleccion, function(m) summary(m)$adj.r.squared, numeric(1)
  ),
  Error_residual = vapply(
    modelos_seleccion, function(m) summary(m)$sigma, numeric(1)
  ),
  AIC = vapply(modelos_seleccion, AIC, numeric(1)),
  BIC = vapply(modelos_seleccion, BIC, numeric(1))
)

modelo_final <- M6

# Aporte de cada predictor al modelo M6
M6_sin_area <- lm(log(`Price(USD)`) ~ Room + Parking, data = datos_modelo)
M6_sin_room <- lm(log(`Price(USD)`) ~ log(Area) + Parking, data = datos_modelo)
M6_sin_parking <- lm(log(`Price(USD)`) ~ log(Area) + Room, data = datos_modelo)

modelos_predictores <- list(
  "M6 completo" = M6,
  "Sin log(Area)" = M6_sin_area,
  "Sin Room" = M6_sin_room,
  "Sin Parking" = M6_sin_parking
)

comparacion_predictores <- data.frame(
  Modelo = names(modelos_predictores),
  R2_ajustado = vapply(
    modelos_predictores, function(m) summary(m)$adj.r.squared, numeric(1)
  ),
  AIC = vapply(modelos_predictores, AIC, numeric(1)),
  BIC = vapply(modelos_predictores, BIC, numeric(1))
)

prueba_parcial <- function(reducido, completo, predictor) {
  resultado <- anova(reducido, completo)
  data.frame(
    Predictor_retirado = predictor,
    Estadistico_F = resultado$F[2],
    Valor_p = resultado$`Pr(>F)`[2],
    Decision = decision(resultado$`Pr(>F)`[2])
  )
}

pruebas_aporte_predictores <- rbind(
  prueba_parcial(M6_sin_area, M6, "log(Area)"),
  prueba_parcial(M6_sin_room, M6, "Room"),
  prueba_parcial(M6_sin_parking, M6, "Parking")
)

# Diagnóstico de los seis modelos
carpeta_diagnosticos <- file.path(carpeta_clase, "diagnosticos_modelos")
dir.create(carpeta_diagnosticos, recursive = TRUE, showWarnings = FALSE)

guardar_diagnostico <- function(modelo, nombre_modelo) {
  residuos <- rstandard(modelo)
  ajustados <- fitted(modelo)
  marco <- model.frame(modelo)
  predictor_principal <- marco[[2]]
  nombre_predictor <- names(marco)[2]

  ruta_grafico <- file.path(
    carpeta_diagnosticos,
    paste0("diagnostico_", nombre_modelo, ".png")
  )

  png(ruta_grafico, width = 1400, height = 1000, res = 150)
  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1), oma = c(0, 0, 2, 0))

  plot(
    ajustados, residuos,
    xlab = "Valores ajustados", ylab = "Residuos estudentizados",
    main = "Residuos vs. ajustados", pch = 1
  )
  abline(h = 0, col = "red", lty = 2)

  qqnorm(residuos, main = "Grafico de probabilidad normal", pch = 1)
  qqline(residuos, col = "red", lwd = 2)

  hist(
    residuos, breaks = "FD", col = "lightblue", border = "white",
    main = "Histograma de residuos", xlab = "Residuos estudentizados"
  )

  plot(
    predictor_principal, residuos,
    xlab = nombre_predictor, ylab = "Residuos estudentizados",
    main = paste("Residuos vs.", nombre_predictor), pch = 1
  )
  abline(h = 0, col = "red", lty = 2)

  mtext(paste("Diagnostico", nombre_modelo), outer = TRUE,
        cex = 1.15, font = 2)
  dev.off()
  ruta_grafico
}

rutas_diagnosticos <- mapply(
  guardar_diagnostico,
  modelo = modelos_seleccion,
  nombre_modelo = names(modelos_seleccion),
  SIMPLIFY = TRUE,
  USE.NAMES = TRUE
)

mostrar_diagnostico <- function(modelo, nombre_modelo) {
  residuos <- rstandard(modelo)
  ajustados <- fitted(modelo)
  marco <- model.frame(modelo)
  predictor_principal <- marco[[2]]
  nombre_predictor <- names(marco)[2]

  par(mfrow = c(2, 2), mar = c(4.2, 4.2, 3, 1), oma = c(0, 0, 2, 0))
  plot(
    ajustados, residuos,
    xlab = "Valores ajustados", ylab = "Residuos estudentizados",
    main = "Residuos vs. ajustados", pch = 1
  )
  abline(h = 0, col = "red", lty = 2)
  qqnorm(residuos, main = "Grafico de probabilidad normal", pch = 1)
  qqline(residuos, col = "red", lwd = 2)
  hist(
    residuos, breaks = "FD", col = "lightblue", border = "white",
    main = "Histograma de residuos", xlab = "Residuos estudentizados"
  )
  plot(
    predictor_principal, residuos,
    xlab = nombre_predictor, ylab = "Residuos estudentizados",
    main = paste("Residuos vs.", nombre_predictor), pch = 1
  )
  abline(h = 0, col = "red", lty = 2)
  mtext(paste("Diagnostico", nombre_modelo), outer = TRUE,
        cex = 1.15, font = 2)
}

if (interactive()) {
  configuracion_grafica <- par(no.readonly = TRUE)
  for (nombre in names(modelos_seleccion)) {
    mostrar_diagnostico(modelos_seleccion[[nombre]], nombre)
  }
  par(configuracion_grafica)
  cat(paste(
    "\nLos diagnosticos M1-M6 estan disponibles en el panel Plots.",
    "Use Previous Plot y Next Plot para recorrerlos.\n"
  ))
}

# Factores de inflación de la varianza
X <- model.matrix(modelo_final)[, -1, drop = FALSE]
fiv <- sapply(seq_len(ncol(X)), function(j) {
  auxiliar <- lm(X[, j] ~ X[, -j, drop = FALSE])
  1 / (1 - summary(auxiliar)$r.squared)
})
tabla_fiv <- data.frame(Predictor = colnames(X), FIV = as.numeric(fiv))

coeficientes <- as.data.frame(coef(summary(modelo_final)))
coeficientes$Parametro <- rownames(coeficientes)
rownames(coeficientes) <- NULL
coeficientes <- coeficientes[, c(5, 1:4)]

resumen_modelo <- data.frame(
  N = nobs(modelo_final),
  R2 = summary(modelo_final)$r.squared,
  R2_ajustado = summary(modelo_final)$adj.r.squared,
  F = unname(summary(modelo_final)$fstatistic[1]),
  GL1 = unname(summary(modelo_final)$fstatistic[2]),
  GL2 = unname(summary(modelo_final)$fstatistic[3]),
  Valor_p_global = pf(summary(modelo_final)$fstatistic[1],
                      summary(modelo_final)$fstatistic[2],
                      summary(modelo_final)$fstatistic[3], lower.tail = FALSE)
)

# Predicciones por perfil de vivienda
perfiles_prediccion <- data.frame(
  Area = rep(c(70, 90, 120), each = 2),
  Room = rep(c(2, 2, 3), each = 2),
  Parking = factor(
    rep(c("Sin estacionamiento", "Con estacionamiento"), 3),
    levels = levels(datos_modelo$Parking)
  )
)

prediccion_log <- predict(
  modelo_final,
  newdata = perfiles_prediccion,
  interval = "prediction",
  level = 0.95
)

tabla_predicciones <- cbind(
  perfiles_prediccion,
  Prediccion_USD = exp(prediccion_log[, "fit"]),
  Limite_inferior_95_USD = exp(prediccion_log[, "lwr"]),
  Limite_superior_95_USD = exp(prediccion_log[, "upr"])
)

# Residuos de M6
datos_usados_modelo <- model.frame(modelo_final)
log_area_usada <- datos_usados_modelo[["log(Area)"]]
residuos_estudentizados <- rstandard(modelo_final)

png(file.path(carpeta_clase, "01_diagnostico_rlm.png"), 1400, 1000, res = 150)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1), oma = c(0, 0, 2, 0))
plot(fitted(modelo_final), residuos_estudentizados,
     xlab = "Valores ajustados", ylab = "Residuos estudentizados",
     main = "Residuos vs. ajustados")
abline(h = 0, col = "red", lty = 2)
plot(log_area_usada, residuos_estudentizados,
     xlab = "log(Area)", ylab = "Residuos estudentizados",
     main = "Residuos vs. log(Area)")
abline(h = 0, col = "red", lty = 2)
hist(residuos_estudentizados, main = "Histograma de residuos",
     xlab = "Residuos estudentizados", col = "lightblue")
qqnorm(residuos_estudentizados, main = "Grafico de probabilidad normal")
qqline(residuos_estudentizados, col = "red", lwd = 2)
mtext("Diagnostico del modelo final", outer = TRUE, cex = 1.15)
dev.off()

# ANOVA por disponibilidad de estacionamiento

modelo_anova <- aov(log(`Price(USD)`) ~ Parking, data = datos_modelo)
tabla_anova <- summary(modelo_anova)[[1]]

bartlett <- bartlett.test(log(`Price(USD)`) ~ Parking, data = datos_modelo)

medianas <- ave(log(datos_modelo[["Price(USD)"]]), datos_modelo$Parking,
                FUN = median)
desviacion_mediana <- abs(log(datos_modelo[["Price(USD)"]]) - medianas)
levene_bf <- anova(lm(desviacion_mediana ~ datos_modelo$Parking))
p_levene <- levene_bf$`Pr(>F)`[1]

mann_parking <- wilcox.test(log(`Price(USD)`) ~ Parking,
                            data = datos_modelo, exact = FALSE)

comparacion_no_ajustada <- aggregate(
  datos_modelo[["Price(USD)"]], list(Parking = datos_modelo$Parking), mean
)
names(comparacion_no_ajustada)[2] <- "Media_Price_USD"

beta_parking <- coef(modelo_final)["ParkingCon estacionamiento"]
efecto_ajustado_porcentaje <- 100 * (exp(beta_parking) - 1)
media_sin_parking <- comparacion_no_ajustada$Media_Price_USD[
  comparacion_no_ajustada$Parking == "Sin estacionamiento"
]
media_con_parking <- comparacion_no_ajustada$Media_Price_USD[
  comparacion_no_ajustada$Parking == "Con estacionamiento"
]
efecto_no_ajustado_porcentaje <- 100 *
  (media_con_parking / media_sin_parking - 1)

contraste_no_ajustado_ajustado <- data.frame(
  Comparacion = c("Diferencia no ajustada", "Efecto ajustado por Area y Room"),
  Porcentaje = unname(c(efecto_no_ajustado_porcentaje,
                        efecto_ajustado_porcentaje))
)

resumen_anova <- data.frame(
  Procedimiento = c("ANOVA clasico", "Bartlett", "Levene-Brown-Forsythe",
                    "Mann-Whitney"),
  Valor_p = c(tabla_anova$`Pr(>F)`[1], bartlett$p.value, p_levene,
              mann_parking$p.value),
  Decision = decision(c(tabla_anova$`Pr(>F)`[1], bartlett$p.value,
                        p_levene, mann_parking$p.value))
)

#Pruebas complementarias

# Precio de referencia en julio de 2020 para 100 m²
precio_referencia_m2 <- 886
superficie_referencia <- 100
precio_referencia_100m2 <- precio_referencia_m2 * superficie_referencia
filas_100 <- which(
  !is.na(datos_modelo$Area) &
    datos_modelo$Area >= 95 & datos_modelo$Area <= 105 &
    !is.na(datos_modelo[["Price(USD)"]])
)
sub_100 <- datos_modelo[filas_100, , drop = FALSE]
prueba_una_media <- t.test(
  sub_100[["Price(USD)"]],
  mu = precio_referencia_100m2
)

comparacion_referencia <- data.frame(
  Periodo_referencia = "Julio de 2020",
  Precio_referencia_USD_m2 = precio_referencia_m2,
  Superficie_de_comparacion_m2 = superficie_referencia,
  Precio_referencia_USD = precio_referencia_100m2,
  N_dataset = nrow(sub_100),
  Precio_promedio_dataset_USD = mean(sub_100[["Price(USD)"]], na.rm = TRUE),
  Diferencia_USD = mean(sub_100[["Price(USD)"]], na.rm = TRUE) -
    precio_referencia_100m2,
  Valor_p = prueba_una_media$p.value,
  Fuente = "Housing and Land Rights Network; datos del Banco Central de Iran"
)

# Superficie según disponibilidad de estacionamiento
prueba_area_parking <- wilcox.test(Area ~ Parking, data = datos_modelo,
                                  exact = FALSE)

room_valido <- datos_modelo$Room[!is.na(datos_modelo$Room)]
room_grupo <- ifelse(room_valido >= 5, "5+", as.character(room_valido))
n <- length(room_grupo)
lambda <- mean(room_valido)
categorias <- c("0", "1", "2", "3", "4", "5+")
observadas <- table(factor(room_grupo, levels = categorias))
probabilidades <- c(dpois(0:4, lambda), ppois(4, lambda, lower.tail = FALSE))
esperadas <- n * probabilidades
if (any(!is.finite(esperadas)) || any(esperadas < 5)) {
  stop("No se cumplen las frecuencias esperadas para la prueba chi-cuadrado.")
}
chi2 <- sum((observadas - esperadas)^2 / esperadas)
gl_chi2 <- length(categorias) - 1 - 1
p_chi2 <- pchisq(chi2, df = gl_chi2, lower.tail = FALSE)
bondad_poisson <- data.frame(
  Categoria = categorias,
  Observada = as.numeric(observadas),
  Esperada = as.numeric(esperadas)
)

resumen_pruebas <- data.frame(
  Prueba = c("t de una media", "Mann-Whitney: Area por Parking",
             "Chi-cuadrado: Room frente a Poisson"),
  Estadistico = c(unname(prueba_una_media$statistic),
                  unname(prueba_area_parking$statistic), chi2),
  Valor_p = c(prueba_una_media$p.value, prueba_area_parking$p.value, p_chi2),
  Decision = decision(c(prueba_una_media$p.value,
                        prueba_area_parking$p.value, p_chi2))
)

# 9. Exportación de resultados ----

write.csv(comparacion_seis_modelos,
          file.path(carpeta_clase, "comparacion_seis_modelos.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(comparacion_predictores,
          file.path(carpeta_clase, "comparacion_modelos_reducidos.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(pruebas_aporte_predictores,
          file.path(carpeta_clase, "pruebas_aporte_predictores.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(coeficientes, file.path(carpeta_clase, "coeficientes_modelo_final.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tabla_fiv, file.path(carpeta_clase, "fiv.csv"), row.names = FALSE)
write.csv(tabla_predicciones,
          file.path(carpeta_clase, "tabla_predicciones.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(resumen_anova, file.path(carpeta_clase, "anova_y_supuestos.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(contraste_no_ajustado_ajustado,
          file.path(carpeta_clase, "parking_no_ajustado_vs_ajustado.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(resumen_pruebas, file.path(carpeta_clase, "pruebas_complementarias.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(comparacion_referencia,
          file.path(carpeta_clase, "comparacion_precio_referencia.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(bondad_poisson, file.path(carpeta_clase, "bondad_poisson.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

cat("\n--- PROCESO DE SELECCION: SEIS MODELOS ---\n")
print(comparacion_seis_modelos)
cat("\nNota: AIC y BIC solo se comparan con igual respuesta y mismas filas.\n")
cat("\n--- GRAFICOS DE DIAGNOSTICO M1-M6 ---\n")
print(normalizePath(rutas_diagnosticos, winslash = "/"))
cat("\n--- COMPARACION DE PREDICTORES ---\n")
print(comparacion_predictores)
cat("\n--- APORTE PARCIAL DE CADA PREDICTOR ---\n")
print(pruebas_aporte_predictores)
cat("\n--- MODELO FINAL M6 ---\n")
print(summary(modelo_final))
cat("\n--- FIV ---\n"); print(tabla_fiv)
cat("\n--- PREDICCIONES PARA PERFILES REPRESENTATIVOS ---\n")
print(tabla_predicciones)
cat("\n--- ANOVA ---\n"); print(tabla_anova)
cat("\n--- PRUEBAS DE VARIANZAS Y ALTERNATIVA NO PARAMETRICA ---\n")
print(resumen_anova)
cat("\n--- PARKING: RESULTADO NO AJUSTADO Y AJUSTADO ---\n")
print(contraste_no_ajustado_ajustado)
cat("\n--- TRES PRUEBAS COMPLEMENTARIAS ---\n"); print(resumen_pruebas)
cat("\n--- COMPARACION CON PRECIO EXTERNO ---\n")
print(comparacion_referencia)
cat("\nFrecuencia esperada minima en chi-cuadrado: ", min(esperadas), "\n")
cat("\nArchivos guardados en: ", carpeta_clase, "\n")
cat("\nEl analisis inferencial finalizo correctamente.\n")
