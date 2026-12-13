# PRACTICA DE REGLAS DE ASOCIACION
# Analisis de patrones de rendimiento y abandono en MotoGP, Moto2 y Moto3 (2012-2021)
# Angie Marquez Sanabria

# 1. CARGAR PAQUETES
paquetes <- c("dplyr", "arules", "arulesViz", "colorspace", "ggplot2", "scales")
faltan <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]
if (length(faltan) > 0) install.packages(faltan)

library(dplyr)
library(arules)
library(arulesViz)
library(colorspace)
library(ggplot2)
library(scales)

theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.background  = element_rect(fill = "white", color = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#E2E8F0", linetype = "dashed"),
      axis.line        = element_line(color = "#334155", linewidth = 0.7),
      plot.title       = element_text(face = "bold", size = 13),
      plot.subtitle    = element_text(color = "#475569", size = 10)
    )
)

# 2. LECTURA E INVESTIGACION PREVIA DE LOS DATOS
resultados <- read.csv("FILTERED_ROWS.csv", stringsAsFactors = FALSE)
circuitos <- read.csv("circuit_data.csv", stringsAsFactors = FALSE, check.names = FALSE)

cat("1. TAMANO Y COLUMNAS DE LOS ARCHIVOS ORIGINALES\n")
cat("Resultados:", nrow(resultados), "filas y", ncol(resultados), "columnas\n")
print(names(resultados))

cat("\nCircuitos:", nrow(circuitos), "filas y", ncol(circuitos), "columnas\n")
print(names(circuitos))

cat("\n2. ESTRUCTURA Y PRIMERAS FILAS\n")
str(resultados)
print(head(resultados, 5))

str(circuitos)
print(head(circuitos, 5))

cat("\n3. VALORES VACIOS (NA) POR COLUMNA\n")
cat("Vacios en resultados:\n")
print(colSums(is.na(resultados)))
cat("\nVacios en circuitos:\n")
print(colSums(is.na(circuitos)))

cat("\n4. RESUMEN POR CATEGORIA Y ANOS\n")
resumen_categorias <- resultados %>%
  group_by(category) %>%
  summarise(
    primer_ano  = min(year),
    ultimo_ano  = max(year),
    total_filas = n(),
    pct_con_vel = round(mean(!is.na(speed)) * 100, 1)
  ) %>%
  arrange(primer_ano)
print(resumen_categorias)

cat("\n5. DISTRIBUCION DE POSICIONES Y CODIGOS ESPECIALES (TOTAL)\n")
cat("Rango de posiciones:", min(resultados$position, na.rm = TRUE), "a", max(resultados$position, na.rm = TRUE), "\n")
print(table(resultados$position, useNA = "ifany"))
cat("Posiciones <= 0 y sus puntos asociados:\n")
print(table(resultados$position[resultados$position <= 0],
            resultados$points[resultados$position <= 0], useNA = "ifany"))

cat("\n6. COMPROBACION DE POSICION DE SALIDA EN CIRCUITOS\n")
print(table(circuitos$`Pole Position`, useNA = "ifany"))

# 3. CALCULAR EXPERIENCIA Y NIVEL HISTORICO ANTES DE RECORTAR A 2012
resultados_ordenados <- resultados %>%
  mutate(
    clase_equivalente = case_when(
      category %in% c("500cc", "MotoGP") ~ "Reina",
      category %in% c("250cc", "Moto2")  ~ "Intermedia",
      category %in% c("125cc", "Moto3")  ~ "Pequena",
      TRUE                               ~ "Otra"
    ),
    fue_top10 = ifelse(!is.na(position) & position >= 1 & position <= 10, 1, 0)
  ) %>%
  arrange(rider, year, sequence) %>%
  group_by(rider) %>%
  mutate(
    carreras_mundial_previas = row_number() - 1,
    top10_acumulados_previos = cumsum(fue_top10) - fue_top10,
    porcentaje_top10_previo  = ifelse(
      carreras_mundial_previas >= 5,
      top10_acumulados_previos / carreras_mundial_previas,
      NA_real_
    )
  ) %>%
  ungroup() %>%
  group_by(rider, clase_equivalente) %>%
  mutate(
    carreras_clase_previas = row_number() - 1
  ) %>%
  ungroup() %>%
  group_by(rider, year, category) %>%
  mutate(
    posicion_anterior = lag(position)
  ) %>%
  ungroup()

datos_modernos <- resultados_ordenados %>%
  filter(year >= 2012, year <= 2021, category %in% c("MotoGP", "Moto2", "Moto3"))

cat("\nParticipaciones seleccionadas para el estudio (2012-2021):", nrow(datos_modernos), "\n")

cat("\n6B. VALIDACIONES EN EL SUBCONJUNTO 2012-2021\n")
cat("Posiciones en 2012-2021 (incluyendo 0 y negativos si existen):\n")
print(table(datos_modernos$position, useNA = "ifany"))
cat("\nComprobacion de sequence por ano:\n")
print(table(datos_modernos$sequence, datos_modernos$year, useNA = "ifany"))
cat("\nTotal marcas distintas (bike_name):", length(unique(datos_modernos$bike_name)), "\n")
print(sort(unique(datos_modernos$bike_name)))
cat("\nNacionalidades distintas (country):", length(unique(datos_modernos$country)), "\n")
print(sort(unique(datos_modernos$country)))

# 4. COMPROBAR NOMBRES DE CIRCUITOS Y UNIR LAS DOS TABLAS
circuitos_etapa <- sort(unique(datos_modernos$circuit_name))
coinciden <- circuitos_etapa %in% circuitos$Name
cat("\n7. CIRCUITOS QUE NO COINCIDEN POR NOMBRE EXACTO\n")
print(circuitos_etapa[!coinciden])

circuitos_limpios <- circuitos %>%
  mutate(
    nombre_union = case_when(
      grepl("Algarve", Name, ignore.case = TRUE)                 ~ "Algarve",
      grepl("Arag", Name, ignore.case = TRUE)                    ~ "Aragón",
      grepl("Assen", Name, ignore.case = TRUE)                   ~ "Assen",
      grepl("Brno", Name, ignore.case = TRUE)                    ~ "Brno",
      grepl("Chang", Name, ignore.case = TRUE)                   ~ "Buriram",
      grepl("Catalunya", Name, ignore.case = TRUE)               ~ "Catalunya",
      grepl("Estoril", Name, ignore.case = TRUE)                 ~ "Estoril",
      grepl("Indianapolis", Name, ignore.case = TRUE)            ~ "Indianapolis",
      grepl("Jerez", Name, ignore.case = TRUE)                   ~ "Jerez",
      grepl("Laguna Seca", Name, ignore.case = TRUE)             ~ "Laguna Seca",
      grepl("Le Mans", Name, ignore.case = TRUE)                 ~ "Le Mans",
      grepl("Lusail", Name, ignore.case = TRUE)                  ~ "Losail",
      grepl("Misano", Name, ignore.case = TRUE)                  ~ "Misano",
      grepl("Motegi", Name, ignore.case = TRUE)                  ~ "Motegi",
      grepl("Mugello", Name, ignore.case = TRUE)                 ~ "Mugello",
      grepl("Phillip Island", Name, ignore.case = TRUE)          ~ "Phillip Island",
      grepl("Ricardo Tormo", Name, ignore.case = TRUE)           ~ "Ricardo Tormo",
      grepl("Hondo", Name, ignore.case = TRUE)                   ~ "Río Hondo",
      grepl("Sachsenring", Name, ignore.case = TRUE)             ~ "Sachsenring",
      grepl("Sepang", Name, ignore.case = TRUE)                  ~ "Sepang",
      grepl("Silverstone", Name, ignore.case = TRUE)             ~ "Silverstone",
      grepl("Spielberg", Name, ignore.case = TRUE)               ~ "Spielberg",
      grepl("Circuit Of The Americas", Name, ignore.case = TRUE) ~ "Texas",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(nombre_union)) %>%
  select(
    nombre_union,
    pais_circuito    = Country,
    longitud_metros  = `Length in meters`,
    curvas_derecha   = `Right Corners`,
    curvas_izquierda = `Left Corners`,
    recta_larga      = `Longest Straight`
  )

duplicados_circuitos <- circuitos_limpios %>%
  count(nombre_union) %>%
  filter(n > 1)
cat("Claves duplicadas en circuitos_limpios:", nrow(duplicados_circuitos), "\n")
if (nrow(duplicados_circuitos) > 0) print(duplicados_circuitos)

datos_unidos <- datos_modernos %>%
  left_join(circuitos_limpios, by = c("circuit_name" = "nombre_union"))

cat("Participaciones antes de unir:", nrow(datos_modernos),
    "| Tras unir:", nrow(datos_unidos),
    "| Circuitos sin emparejar (NA):", sum(is.na(datos_unidos$pais_circuito)), "\n")

# 5. TRANSFORMAR NUMEROS EN CATEGORIAS Y DESCARTAR COLUMNAS OBVIAS
datos_preparados <- datos_unidos %>%
  group_by(category, circuit_name) %>%
  mutate(vel_normal_circuito = median(speed, na.rm = TRUE)) %>%
  ungroup() %>%
  group_by(year, category, circuit_name) %>%
  mutate(
    vel_esta_carrera = median(speed, na.rm = TRUE),
    diferencia_vel   = vel_esta_carrera - vel_normal_circuito
  ) %>%
  ungroup() %>%
  group_by(year) %>%
  mutate(avance_temporada = sequence / max(sequence)) %>%
  ungroup() %>%
  mutate(
    Categoria = factor(category, levels = c("MotoGP", "Moto2", "Moto3")),

    Epoca = factor(
      ifelse(year <= 2015, "2012_2015", "2016_2021"),
      levels = c("2012_2015", "2016_2021")
    ),

    MomentoTemporada = factor(
      case_when(
        avance_temporada <= 1/3 ~ "Inicio",
        avance_temporada <= 2/3 ~ "Mitad",
        TRUE                    ~ "Final"
      ),
      levels = c("Inicio", "Mitad", "Final")
    ),

    marca_min = tolower(trimws(bike_name)),
    Marca = factor(case_when(
      is.na(marca_min) | marca_min == ""                           ~ NA_character_,
      grepl("kalex", marca_min) & !grepl("ktm", marca_min)         ~ "Kalex",
      grepl("honda", marca_min)                                    ~ "Honda",
      grepl("ktm|husqvarna|gasgas", marca_min)                     ~ "KTM",
      grepl("ducati", marca_min)                                   ~ "Ducati",
      grepl("yamaha", marca_min)                                   ~ "Yamaha",
      grepl("aprilia", marca_min) | marca_min %in% c("art", "apr") ~ "Aprilia",
      grepl("suzuki", marca_min)                                   ~ "Suzuki",
      grepl("suter", marca_min)                                    ~ "Suter",
      grepl("speed up|boscoscuro", marca_min)                      ~ "SpeedUp",
      grepl("mahindra|peugeot", marca_min)                         ~ "Mahindra",
      TRUE                                                         ~ "Otras"
    )),

    pais_limpio = trimws(country),
    PaisPiloto = factor(case_when(
      is.na(pais_limpio) | pais_limpio == "" ~ NA_character_,
      pais_limpio == "ES" ~ "Espana",
      pais_limpio == "IT" ~ "Italia",
      pais_limpio %in% c("GB","FR","DE","CH","CZ","NL","PT","BE","AT","FI","SM",
                         "IE","SE","PL","HU","SK","DK","NO","UA","RU","TR","AD") ~ "Otros_Europa",
      pais_limpio %in% c("JP","AU","MY","TH","ID","CN","NZ","IN","KR","QA")       ~ "Asia_Oceania",
      TRUE ~ "America_Africa"
    )),

    CorreEnCasa = factor(
      case_when(
        is.na(pais_limpio) | pais_limpio == "" | is.na(pais_circuito) | pais_circuito == "" ~ NA_character_,
        pais_limpio == pais_circuito ~ "Si",
        TRUE                         ~ "No"
      ),
      levels = c("Si", "No")
    ),

    VelocidadRelativa = factor(
      case_when(
        is.na(diferencia_vel) ~ NA_character_,
        diferencia_vel < -6   ~ "Muy_Lenta",
        diferencia_vel <= 1.5 ~ "Normal",
        TRUE                  ~ "Rapida"
      ),
      levels = c("Muy_Lenta", "Normal", "Rapida")
    ),

    TamanoCircuito = factor(
      case_when(
        is.na(longitud_metros)  ~ NA_character_,
        longitud_metros < 4300  ~ "Corto",
        longitud_metros <= 5000 ~ "Medio",
        TRUE                    ~ "Largo"
      ),
      levels = c("Corto", "Medio", "Largo")
    ),

    dif_curvas = curvas_derecha - curvas_izquierda,
    TipoCurvas = factor(
      case_when(
        is.na(dif_curvas) ~ NA_character_,
        dif_curvas < 0    ~ "Mas_Izquierdas",
        dif_curvas <= 3   ~ "Ligeramente_Derechas",
        TRUE              ~ "Muchas_Derechas"
      ),
      levels = c("Mas_Izquierdas", "Ligeramente_Derechas", "Muchas_Derechas")
    ),

    RectaPrincipal = factor(
      case_when(
        is.na(recta_larga) ~ NA_character_,
        recta_larga < 750  ~ "Corta",
        recta_larga <= 980 ~ "Media",
        TRUE               ~ "Larga"
      ),
      levels = c("Corta", "Media", "Larga")
    ),

    Experiencia = factor(
      case_when(
        carreras_clase_previas < 18 ~ "Novato",
        carreras_clase_previas < 54 ~ "Intermedio",
        TRUE                        ~ "Veterano"
      ),
      levels = c("Novato", "Intermedio", "Veterano")
    ),

    NivelPiloto = factor(
      case_when(
        carreras_mundial_previas < 5   ~ "Debutante",
        porcentaje_top10_previo < 0.20 ~ "Bajo",
        porcentaje_top10_previo < 0.50 ~ "Medio",
        TRUE                           ~ "Alto"
      ),
      levels = c("Debutante", "Bajo", "Medio", "Alto")
    ),

    CarreraAnterior = factor(
      case_when(
        is.na(posicion_anterior)                          ~ "Primera_Carrera_Ano",
        posicion_anterior < 0                             ~ "Abandono",
        posicion_anterior >= 1 & posicion_anterior <= 3   ~ "Podio",
        posicion_anterior >= 4 & posicion_anterior <= 10  ~ "Top10",
        posicion_anterior >= 11 & posicion_anterior <= 15 ~ "Puntos",
        posicion_anterior >= 16                           ~ "SinPuntos",
        TRUE                                              ~ NA_character_
      ),
      levels = c("Primera_Carrera_Ano", "Podio", "Top10", "Puntos", "SinPuntos", "Abandono")
    ),

    Resultado = factor(
      case_when(
        is.na(position)                 ~ NA_character_,
        position < 0                    ~ "Abandono",
        position >= 1 & position <= 3   ~ "Podio",
        position >= 4 & position <= 10  ~ "Top10",
        position >= 11 & position <= 15 ~ "Puntos",
        position >= 16                  ~ "SinPuntos",
        TRUE                            ~ NA_character_
      ),
      levels = c("Podio", "Top10", "Puntos", "SinPuntos", "Abandono")
    )
  )

# 6. CONVERTIR A TRANSACCIONES Y EXPLORACION INICIAL
columnas_estudio <- c(
  "Categoria", "Epoca", "MomentoTemporada", "Marca",
  "PaisPiloto", "CorreEnCasa", "VelocidadRelativa",
  "TamanoCircuito", "TipoCurvas", "RectaPrincipal",
  "Experiencia", "NivelPiloto", "CarreraAnterior", "Resultado"
)

cat("\n7B. VALORES AUSENTES (NA) EN LAS 14 VARIABLES DE ESTUDIO\n")
print(colSums(is.na(datos_preparados[, columnas_estudio])))

tabla_reglas <- as.data.frame(datos_preparados %>% select(all_of(columnas_estudio)))

transacciones <- as(tabla_reglas, "transactions")

cat("\n8. RESUMEN DE LA MATRIZ DE TRANSACCIONES\n")
print(summary(transacciones))

frec <- sort(itemFrequency(transacciones), decreasing = TRUE)[1:18]
df_g1 <- data.frame(item = reorder(names(frec), frec), valor = as.numeric(frec))

g1 <- ggplot(df_g1, aes(item, valor)) +
  geom_col(fill = "#1B4965", width = 0.7) +
  geom_text(aes(label = percent(valor, 0.1)), hjust = -0.15, size = 3.5, fontface = "bold") +
  coord_flip() +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Elementos mas frecuentes en las participaciones (Top 18)",
       subtitle = paste0("Porcentaje sobre ", length(transacciones), " participaciones piloto-carrera (2012-2021)"),
       x = NULL, y = "Soporte")
ggsave("grafico1_frecuencia_items.png", g1, width = 9, height = 6, dpi = 150)

# 7. CONJUNTOS FRECUENTES, CERRADOS Y MAXIMALES
conjuntos_frecuentes <- apriori(
  transacciones,
  parameter = list(support = 0.10, target = "frequent", maxlen = 10),
  control   = list(verbose = FALSE)
)

conjuntos_cerrados  <- conjuntos_frecuentes[is.closed(conjuntos_frecuentes)]
conjuntos_maximales <- conjuntos_frecuentes[is.maximal(conjuntos_frecuentes)]

cat("\n9. CONJUNTOS FRECUENTES (soporte >= 10%, hasta 10 elementos)\n")
cat("Total frecuentes:", length(conjuntos_frecuentes), "\n")
cat("Total cerrados:  ", length(conjuntos_cerrados), "\n")
cat("Total maximales: ", length(conjuntos_maximales), "\n")

cat("\nLos 10 conjuntos maximales mas frecuentes:\n")
inspect(head(sort(conjuntos_maximales, by = "support"), 10))

df_g2 <- data.frame(
  tipo = factor(c("Frecuentes", "Cerrados", "Maximales"), levels = c("Frecuentes", "Cerrados", "Maximales")),
  cantidad = c(length(conjuntos_frecuentes), length(conjuntos_cerrados), length(conjuntos_maximales))
)

g2 <- ggplot(df_g2, aes(tipo, cantidad, fill = tipo)) +
  geom_col(width = 0.5, show.legend = FALSE) +
  geom_text(aes(label = cantidad), vjust = -0.4, size = 4, fontface = "bold") +
  scale_fill_manual(values = c("#1B4965", "#2A9D8F", "#E07A5F")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Simplificacion de conjuntos frecuentes (soporte >= 10%)",
       subtitle = paste0("De ", length(conjuntos_frecuentes), " frecuentes a ",
                         length(conjuntos_cerrados), " cerrados y ",
                         length(conjuntos_maximales), " maximales"),
       x = NULL, y = "Cantidad")
ggsave("grafico2_conjuntos_frecuentes.png", g2, width = 7.5, height = 4.8, dpi = 150)
cat("Grafico guardado correctamente: grafico2_conjuntos_frecuentes.png\n")

# 8. PRUEBA GLOBAL SIN DIRIGIR (DEMOSTRACION DE REGLAS OBVIAS)
reglas_ciegas <- apriori(
  transacciones,
  parameter = list(support = 0.05, confidence = 0.80, minlen = 2, maxlen = 3),
  control   = list(verbose = FALSE)
)

cat("\n10. PRUEBA SIN DIRIGIR (soporte >= 5%, confianza >= 80%)\n")
cat("Reglas generadas sin filtro de objetivo:", length(reglas_ciegas), "\n")
cat("Ejemplo de las 10 reglas con mayor confianza (en su mayoria obvias):\n")
inspect(head(sort(reglas_ciegas, by = "confidence"), 10))

# 9. BUSQUEDA DIRIGIDA AL RESULTADO DE LA CARRERA
objetivos_resultado <- c(
  "Resultado=Podio",
  "Resultado=Top10",
  "Resultado=Puntos",
  "Resultado=SinPuntos",
  "Resultado=Abandono"
)

reglas_resultado <- apriori(
  transacciones,
  parameter  = list(support = 0.015, confidence = 0.25, minlen = 2, maxlen = 4),
  appearance = list(default = "lhs", rhs = objetivos_resultado),
  control    = list(verbose = FALSE)
)

cat("\n11. REGLAS DIRIGIDAS HACIA EL RESULTADO\n")
cat("Reglas brutas encontradas:", length(reglas_resultado), "\n")

reglas_ordenadas <- sort(reglas_resultado, by = "confidence")
es_redundante    <- is.redundant(reglas_ordenadas, measure = "confidence")
reglas_limpias   <- reglas_ordenadas[!es_redundante]

cat("Reglas redundantes eliminadas:", sum(es_redundante), "\n")
cat("Reglas limpias finales:       ", length(reglas_limpias), "\n")

medidas_extra <- interestMeasure(
  reglas_limpias,
  measure      = c("phi", "leverage", "conviction", "hyperConfidence"),
  transactions = transacciones
)
quality(reglas_limpias) <- cbind(quality(reglas_limpias), medidas_extra)

cat("\nResumen general de las reglas limpias hacia Resultado:\n")
print(summary(reglas_limpias))

# 10. INSPECCION DE LOS MEJORES PATRONES POR TIPO DE RESULTADO
cat("\n--- TOP 10 REGLAS QUE EXPLICAN EL PODIO (ordenadas por lift) ---\n")
reglas_podio <- subset(reglas_limpias, subset = rhs %in% "Resultado=Podio" & lift > 1.2)
cat("Total reglas de Podio (lift > 1.2):", length(reglas_podio), "\n")
inspect(head(sort(reglas_podio, by = "lift"), 10))

cat("\n--- TOP 10 REGLAS QUE EXPLICAN EL ABANDONO (ordenadas por lift) ---\n")
reglas_abandono <- subset(reglas_limpias, subset = rhs %in% "Resultado=Abandono" & lift > 1.2)
cat("Total reglas de Abandono (lift > 1.2):", length(reglas_abandono), "\n")
inspect(head(sort(reglas_abandono, by = "lift"), 10))

cat("\n--- TOP 10 REGLAS QUE EXPLICAN QUEDARSE SIN PUNTOS (ordenadas por lift) ---\n")
reglas_sinpuntos <- subset(reglas_limpias, subset = rhs %in% "Resultado=SinPuntos" & lift > 1.2)
cat("Total reglas de SinPuntos (lift > 1.2):", length(reglas_sinpuntos), "\n")
inspect(head(sort(reglas_sinpuntos, by = "lift"), 10))

g3 <- ggplot(quality(reglas_limpias), aes(support, confidence, color = lift)) +
  geom_point(alpha = 0.75, size = 2.3) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  scale_color_gradient(low = "#CBD5E1", high = "#B91C1C", name = "Lift") +
  labs(title = paste0("Calidad de las ", length(reglas_limpias), " reglas limpias hacia el Resultado"),
       subtitle = "Soporte frente a confianza coloreado por lift",
       x = "Soporte", y = "Confianza")
ggsave("grafico3_dispersion_reglas_globales.png", g3, width = 9, height = 5.5, dpi = 150)

png("grafico3b_arulesViz_twokey.png", width = 1200, height = 750, res = 150)
p_arules <- plot(reglas_limpias, method = "two-key plot",
                 main = paste0("Grafico Two-Key (arulesViz) de las ", length(reglas_limpias), " reglas limpias"))
if (inherits(p_arules, "gg")) print(p_arules)
dev.off()

# 11. REGLAS ESTRUCTURALES (QUITANDO LA CARRERA ANTERIOR)
items_previos <- grep("^CarreraAnterior=", itemLabels(transacciones), value = TRUE)

reglas_sin_inercia <- apriori(
  transacciones,
  parameter  = list(support = 0.015, confidence = 0.22, minlen = 2, maxlen = 4),
  appearance = list(
    rhs  = c("Resultado=Podio", "Resultado=Abandono"),
    none = items_previos
  ),
  control = list(verbose = FALSE)
)

reglas_sin_inercia <- sort(reglas_sin_inercia, by = "confidence")
reglas_sin_inercia <- reglas_sin_inercia[!is.redundant(reglas_sin_inercia, measure = "confidence")]
reglas_sin_inercia <- sort(reglas_sin_inercia, by = "lift")

quality(reglas_sin_inercia) <- cbind(
  quality(reglas_sin_inercia),
  interestMeasure(reglas_sin_inercia, measure = c("phi", "leverage", "conviction"), transactions = transacciones)
)

cat("\n12. REGLAS ESTRUCTURALES DE PODIO (SIN CARRERA ANTERIOR)\n")
inspect(head(subset(reglas_sin_inercia, rhs %in% "Resultado=Podio"), 8))

cat("\n13. REGLAS ESTRUCTURALES DE ABANDONO (SIN CARRERA ANTERIOR)\n")
inspect(head(subset(reglas_sin_inercia, rhs %in% "Resultado=Abandono"), 8))

# 12. ANALISIS POR GRUPOS (A): MOTOGP vs MOTO2 vs MOTO3 (CRITERIOS COMUNES)
analizar_grupo_categoria <- function(nombre_cat, conf_minima = 0.20) {
  datos_cat <- tabla_reglas[tabla_reglas$Categoria == nombre_cat, ]
  datos_cat$Categoria       <- NULL
  datos_cat$CarreraAnterior <- NULL

  trans_cat <- as(datos_cat, "transactions")

  reglas_cat <- apriori(
    trans_cat,
    parameter  = list(support = 0.02, confidence = conf_minima, minlen = 2, maxlen = 3),
    appearance = list(default = "lhs", rhs = c("Resultado=Podio", "Resultado=Abandono")),
    control    = list(verbose = FALSE)
  )

  reglas_cat <- sort(reglas_cat, by = "confidence")
  reglas_cat <- reglas_cat[!is.redundant(reglas_cat, measure = "confidence")]
  reglas_cat <- sort(reglas_cat, by = "lift")

  cat("\n--- CATEGORIA:", nombre_cat, "(participaciones =", nrow(datos_cat), ") ---\n")
  cat("Mejores reglas de PODIO:\n")
  inspect(head(subset(reglas_cat, rhs %in% "Resultado=Podio"), 5))
  cat("Mejores reglas de ABANDONO:\n")
  inspect(head(subset(reglas_cat, rhs %in% "Resultado=Abandono"), 4))

  return(reglas_cat)
}

reglas_motogp <- analizar_grupo_categoria("MotoGP", conf_minima = 0.20)
reglas_moto2  <- analizar_grupo_categoria("Moto2",  conf_minima = 0.20)
reglas_moto3  <- analizar_grupo_categoria("Moto3",  conf_minima = 0.20)

# 13. ANALISIS POR GRUPOS (B): COMPARACION DE PERIODOS 2012-2015 vs 2016-2021 (MOTOGP)
cat("\n14. COMPARACION DE PERIODOS EN MOTOGP (2012-2015 vs 2016-2021)\n")
for (periodo in c("2012_2015", "2016_2021")) {
  datos_ep <- tabla_reglas[tabla_reglas$Categoria == "MotoGP" & tabla_reglas$Epoca == periodo, ]
  datos_ep$Categoria       <- NULL
  datos_ep$Epoca           <- NULL
  datos_ep$CarreraAnterior <- NULL

  trans_ep <- as(datos_ep, "transactions")
  r_ep <- apriori(
    trans_ep,
    parameter  = list(support = 0.02, confidence = 0.18, minlen = 2, maxlen = 3),
    appearance = list(default = "lhs", rhs = "Resultado=Podio"),
    control    = list(verbose = FALSE)
  )
  r_ep <- sort(r_ep, by = "confidence")
  r_ep <- r_ep[!is.redundant(r_ep, measure = "confidence")]
  r_ep <- sort(r_ep, by = "lift")

  cat("\nMotoGP en", periodo, "(participaciones =", nrow(datos_ep), "):\n")
  inspect(head(r_ep, 5))
}

df_g4 <- tabla_reglas %>%
  filter(Categoria == "MotoGP", Marca %in% c("Yamaha", "Honda", "Suzuki", "Ducati", "KTM", "Aprilia"),
         !is.na(Resultado)) %>%
  group_by(Marca, Epoca) %>%
  summarise(pct_podio = mean(Resultado == "Podio"), .groups = "drop") %>%
  mutate(Marca = factor(Marca, levels = c("Yamaha", "Honda", "Suzuki", "Ducati", "KTM", "Aprilia")))

g4 <- ggplot(df_g4, aes(Marca, pct_podio, fill = Epoca)) +
  geom_col(position = position_dodge(0.75), width = 0.65) +
  geom_text(aes(label = percent(pct_podio, 0.1)), position = position_dodge(0.75),
            vjust = -0.4, size = 3.3, fontface = "bold") +
  scale_fill_manual(values = c("2012_2015" = "#1B4965", "2016_2021" = "#E07A5F"),
                    labels = c("Periodo 2012-2015", "Periodo 2016-2021"), name = "") +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.16))) +
  labs(title = "Porcentaje de participaciones en Podio por marca en MotoGP",
       subtitle = "Comparacion descriptiva entre los periodos 2012-2015 y 2016-2021",
       x = "Marca", y = "Porcentaje de podios") +
  theme(legend.position = "top")
ggsave("grafico4_cambio_2016_motogp.png", g4, width = 9.5, height = 5.5, dpi = 150)

# 14. COMPROBACION DEL EFECTO DE CORRER EN CASA
df_g5 <- tabla_reglas %>%
  filter(!is.na(PaisPiloto), !is.na(CorreEnCasa), !is.na(Resultado)) %>%
  mutate(
    Grupo = ifelse(PaisPiloto %in% c("Espana", "Italia"), "Espana e Italia", "Resto del Mundo"),
    Lugar = ifelse(CorreEnCasa == "Si", "En casa", "Fuera de casa")
  ) %>%
  group_by(Grupo, Lugar) %>%
  summarise(pct_podio = mean(Resultado == "Podio"), participaciones = n(), .groups = "drop")

cat("\n=== 15. COMPROBACION DEL EFECTO DE CORRER EN CASA ===\n")
print(as.data.frame(df_g5))

g5 <- ggplot(df_g5, aes(Grupo, pct_podio, fill = Lugar)) +
  geom_col(position = position_dodge(0.7), width = 0.55) +
  geom_text(aes(label = percent(pct_podio, 0.1)), position = position_dodge(0.7),
            vjust = -0.4, size = 3.8, fontface = "bold") +
  scale_fill_manual(values = c("En casa" = "#2A9D8F", "Fuera de casa" = "#94A3B8"), name = "") +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Porcentaje de participaciones en Podio segun correr en casa y procedencia",
       subtitle = "Comparacion estratificada entre Espana e Italia y el Resto del Mundo",
       x = NULL, y = "Porcentaje de podios") +
  theme(legend.position = "top")
ggsave("grafico5_correr_en_casa.png", g5, width = 8.5, height = 5.2, dpi = 150)
cat("\nGraficos 4 y 5 guardados correctamente.\n")

# 15. PATRONES EN MOTOGP: VELOCIDAD RELATIVA Y SENTIDO DEL CIRCUITO
cat("\n16. VELOCIDAD RELATIVA DE CARRERA: RESULTADO SEGUN NIVEL DEL PILOTO\n")
tabla_vel <- prop.table(
  table(tabla_reglas$VelocidadRelativa, tabla_reglas$NivelPiloto, tabla_reglas$Resultado),
  margin = c(1, 2)
) * 100
cat("Porcentaje de ABANDONO en VelocidadRelativa Muy_Lenta vs Normal por nivel de piloto:\n")
print(round(tabla_vel[c("Muy_Lenta", "Normal"), , "Abandono"], 1))
cat("\nPorcentaje de PODIO en VelocidadRelativa Muy_Lenta vs Normal por nivel de piloto:\n")
print(round(tabla_vel[c("Muy_Lenta", "Normal"), , "Podio"], 1))

cat("\n17. ESPECIALIZACION POR CIRCUITO Y VELOCIDAD RELATIVA EN MOTOGP (PODIOS %)\n")
mgp_top <- tabla_reglas %>%
  filter(Categoria == "MotoGP", Marca %in% c("Honda", "Yamaha", "Ducati", "Suzuki"),
         !is.na(Resultado)) %>%
  droplevels()

cat("Podios (%) segun sentido de curvas (Muchas_Derechas vs Mas_Izquierdas):\n")
print(round(prop.table(table(mgp_top$Marca, mgp_top$TipoCurvas, mgp_top$Resultado == "Podio"), margin = c(1, 2))[, , "TRUE"] * 100, 1))

cat("\nPodios (%) segun velocidad relativa (Muy_Lenta vs Normal):\n")
print(round(prop.table(table(mgp_top$Marca, mgp_top$VelocidadRelativa, mgp_top$Resultado == "Podio"), margin = c(1, 2))[, c("Muy_Lenta", "Normal"), "TRUE"] * 100, 1))

df_g6 <- mgp_top %>%
  filter(TipoCurvas %in% c("Mas_Izquierdas", "Muchas_Derechas")) %>%
  group_by(Marca, TipoCurvas) %>%
  summarise(pct_podio = mean(Resultado == "Podio"), .groups = "drop")

g6 <- ggplot(df_g6, aes(Marca, pct_podio, fill = TipoCurvas)) +
  geom_col(position = position_dodge(0.72), width = 0.6) +
  geom_text(aes(label = percent(pct_podio, 0.1)), position = position_dodge(0.72),
            vjust = -0.4, size = 3.6, fontface = "bold") +
  scale_fill_manual(values = c("Mas_Izquierdas" = "#2A9D8F", "Muchas_Derechas" = "#1B4965"),
                    labels = c("Mas curvas a izquierdas (antihorario)", "Muchas curvas a derechas"), name = "") +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Geometria del circuito: participaciones en Podio por marca en MotoGP",
       subtitle = "Comparacion segun sentido predominante de las curvas del circuito",
       x = "Marca", y = "Porcentaje de podios") +
  theme(legend.position = "top")
ggsave("grafico6_geometria_circuito_motogp.png", g6, width = 9, height = 5.3, dpi = 150)

# 16. ANALISIS CON ITEMS NEGADOS 
tabla_negados <- tabla_reglas %>%
  mutate(
    res_Podio     = factor(Resultado == "Podio",     levels = c(TRUE, FALSE)),
    res_Top10     = factor(Resultado == "Top10",     levels = c(TRUE, FALSE)),
    res_SinPuntos = factor(Resultado == "SinPuntos", levels = c(TRUE, FALSE)),
    res_Abandono  = factor(Resultado == "Abandono",  levels = c(TRUE, FALSE)),
    nivel_Bajo    = factor(NivelPiloto == "Bajo",    levels = c(TRUE, FALSE)),
    nivel_Medio   = factor(NivelPiloto == "Medio",   levels = c(TRUE, FALSE)),
    nivel_Alto    = factor(NivelPiloto == "Alto",    levels = c(TRUE, FALSE))
  ) %>%
  select(-Resultado, -NivelPiloto)

trans_negadas <- as(tabla_negados, "transactions")

reglas_neg_brutas <- apriori(
  trans_negadas,
  parameter = list(support = 0.05, confidence = 0.95, minlen = 2, maxlen = 2),
  control   = list(verbose = FALSE)
)
cat("\n18. ITEMS NEGADOS (INDICADORES BINARIOS): EJEMPLO DE REGLAS TRIVIALES\n")
inspect(head(subset(reglas_neg_brutas, rhs %in% "nivel_Alto=FALSE"), 4))

reglas_neg_utiles <- apriori(
  trans_negadas,
  parameter  = list(support = 0.015, confidence = 0.24, minlen = 2, maxlen = 4),
  appearance = list(default = "lhs", rhs = c("res_Abandono=TRUE", "res_Podio=FALSE")),
  control    = list(verbose = FALSE)
)

reglas_neg_utiles <- subset(reglas_neg_utiles, subset = !(lhs %pin% "res_"))
n_nivel_lhs <- sapply(gregexpr("nivel_", labels(lhs(reglas_neg_utiles))), function(m) sum(m > 0))
reglas_neg_utiles <- reglas_neg_utiles[n_nivel_lhs <= 1]

reglas_neg_utiles <- sort(reglas_neg_utiles, by = "confidence")
reglas_neg_utiles <- reglas_neg_utiles[!is.redundant(reglas_neg_utiles, measure = "confidence")]
reglas_neg_utiles <- reglas_neg_utiles[!duplicated(reglas_neg_utiles)]

quality(reglas_neg_utiles) <- cbind(
  quality(reglas_neg_utiles),
  interestMeasure(reglas_neg_utiles, measure = c("phi", "leverage", "conviction"), transactions = trans_negadas)
)

cat("\nReglas utiles con indicadores binarios (tras depuracion):", length(reglas_neg_utiles), "\n")
cat("Top 6 reglas con item negado (=FALSE) en LHS para Abandono (res_Abandono=TRUE):\n")
reglas_neg_ab <- subset(reglas_neg_utiles, rhs %in% "res_Abandono=TRUE" & lhs %pin% "=FALSE")
inspect(head(sort(reglas_neg_ab, by = "lift"), 6))

cat("\nTop 6 reglas para NO hacer Podio (res_Podio=FALSE):\n")
reglas_neg_nopodio <- subset(reglas_neg_utiles, rhs %in% "res_Podio=FALSE")
inspect(head(sort(reglas_neg_nopodio, by = "lift"), 6))

# 17. EXPORTACION DE RESULTADOS A CSV
write(reglas_limpias,     file = "reglas_globales_limpias.csv", sep = ",", quote = TRUE, row.names = FALSE)
write(reglas_sin_inercia, file = "reglas_estructurales.csv",    sep = ",", quote = TRUE, row.names = FALSE)
write(reglas_neg_utiles,  file = "reglas_items_negados.csv",    sep = ",", quote = TRUE, row.names = FALSE)
cat("\nArchivos CSV de reglas exportados correctamente.\n")