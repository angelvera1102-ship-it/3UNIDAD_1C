# ============================================================================
# ANÁLISIS ESTADÍSTICO - GERMINACIÓN DE SEMILLAS DE MAÍZ
# Diseño Completamente Aleatorizado (DCA)
# Factor: Dosis de agua (5, 10, 15 y 20 ml) - 4 tratamientos x 3 réplicas = 12 U.E.
#
# Contenido del script:
#   1. Instalación / carga de paquetes
#   2. Importación de datos desde Google Sheets (hoja "fb")
#   3. Preparación de datos
#   4. Gráficos exploratorios: puntos por réplica y boxplots
#   5. Supuestos: Normalidad (Shapiro-Wilk) y Homogeneidad de varianzas (Levene)
#   6. ANOVA
#   7. Prueba de Tukey (p <= 0.05) con letras (a = mayor media)
#   8. Gráfico combinado: Boxplot + letras de Tukey en una sola imagen
#   9. PCA y correlación de las 5 variables
#  10. Gráficos de BARRAS con letras estadísticas de Tukey (a = mayor media)
# ============================================================================


# ----------------------------------------------------------------------------
# 1. PAQUETES
# ----------------------------------------------------------------------------
paquetes <- c(
  "googlesheets4",   # importar datos desde Google Sheets
  "dplyr",           # manipulación de datos
  "tidyr",           # reordenar datos (pivot_longer, etc.)
  "purrr",           # limpieza de columnas (map_chr)
  "ggplot2",         # gráficos
  "car",             # prueba de Levene
  "agricolae",       # prueba de Tukey con letras
  "FactoMineR",      # PCA
  "factoextra",      # visualización de PCA
  "corrplot",        # gráfico de correlación
  "patchwork",       # combinar gráficos en una sola imagen
  "readr"            # lectura de csv (alternativa de importación)
)

instalar <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]
if (length(instalar) > 0) install.packages(instalar, dependencies = TRUE)

invisible(lapply(paquetes, library, character.only = TRUE))


# ----------------------------------------------------------------------------
# 2. IMPORTACIÓN DE DATOS DESDE GOOGLE SHEETS (hoja "fb")
# ----------------------------------------------------------------------------

url_sheet <- "https://docs.google.com/spreadsheets/d/1vMQBd6VJYS6mYXDDe2rkIJMVqlWQtOYwxuc6EJwLTGw/edit?gid=804490977#gid=804490977"

# --- Opción A (recomendada si la hoja tiene acceso "cualquiera con el enlace") ---
# Evita el login interactivo de Google:
gs4_deauth()

datos <- read_sheet(url_sheet, sheet = "fb")

# Limpieza: convertir columnas numéricas con coma decimal a formato numérico
datos <- datos %>%
  mutate(
    `ap(cm)` = map_chr(`ap(cm)`, ~ as.character(.x)),
    `lr(cm)` = map_chr(`lr(cm)`, ~ as.character(.x)),
    `ap(cm)` = as.numeric(gsub(",", ".", `ap(cm)`)),
    `lr(cm)` = as.numeric(gsub(",", ".", `lr(cm)`))
  )

# --- Opción B (alternativa, si la Opción A falla por permisos) ---
# Descomenta estas líneas y coméntalas en la Opción A si es necesario:
#
# id_sheet <- "1fg02ooTLwNYIEmRUKJFeJXWg0Et0gcJT"
# gid      <- "804490977"
# url_csv  <- paste0("https://docs.google.com/spreadsheets/d/", id_sheet,
#                     "/export?format=csv&gid=", gid)
# datos <- read_csv(url_csv)

# Revisar la estructura de los datos importados
str(datos)
head(datos)


# ----------------------------------------------------------------------------
# 3. PREPARACIÓN DE DATOS
# ----------------------------------------------------------------------------

# IMPORTANTE: ajusta los nombres de columnas EXACTAMENTE como aparecen en tu
# hoja "fb" si difieren de los siguientes:
#   Rep          -> repeticiones del tratamiento
#   Tratamientos -> dosis de agua (5ml, 10ml, 15ml, 20ml)
#   G(%)         -> porcentaje de germinación
#   ap(cm)       -> altura de planta
#   lr(cm)       -> longitud de raíz

# Renombra aquí si tus columnas tienen otro nombre en la hoja:
# datos <- datos %>% rename(Tratamiento = NombreOriginalDeLaColumnaDosis)

datos$Rep          <- as.factor(datos$Rep)
datos$Tratamientos <- as.factor(datos$Tratamientos)

# Vector con las 5 variables de respuesta a analizar.
# Se incluyen las 3 variables mencionadas (G%, ap, lr). Agrega aquí los
# nombres EXACTOS de las 2 variables restantes de tu hoja "fb":
variables <- c("G(%)", "ap(cm)", "lr(cm)", "Variable4", "Variable5")

# Se conservan solo las variables que existan realmente en la base de datos
variables <- variables[variables %in% names(datos)]
cat("Variables detectadas para el análisis:\n")
print(variables)


# ----------------------------------------------------------------------------
# 4. GRÁFICOS EXPLORATORIOS: PUNTOS POR RÉPLICA
# ----------------------------------------------------------------------------

dir.create("graficos_exploratorios", showWarnings = FALSE)

for (var in variables) {
  
  g_puntos <- ggplot(datos, aes(x = Tratamientos, y = .data[[var]],
                                color = Rep, shape = Rep)) +
    geom_point(size = 3, position = position_jitter(width = 0.05)) +
    labs(title = paste("Réplicas por tratamientos -", var),
         x = "Tratamientos (dosis de agua)", y = var) +
    theme_bw()
  
  print(g_puntos)
  
  ggsave(filename = paste0("graficos_exploratorios/puntos_", gsub("[()%]", "", var), ".png"),
         plot = g_puntos, width = 6, height = 4, dpi = 300)
}

# ----------------------------------------------------------------------------
# 5. SUPUESTOS: NORMALIDAD (SHAPIRO-WILK) Y HOMOGENEIDAD DE VARIANZAS (LEVENE)
# ----------------------------------------------------------------------------

resultados_supuestos <- data.frame()

for (var in variables) {
  
  # Construir la fórmula correctamente
  formula_var <- as.formula(
    paste0("`", var, "` ~ Tratamientos")
  )
  
  # Modelo ANOVA
  modelo_temp <- aov(formula_var, data = datos)
  
  # Prueba de normalidad
  shapiro_test <- shapiro.test(residuals(modelo_temp))
  
  # Prueba de homogeneidad de varianzas
  levene_test <- car::leveneTest(formula_var, data = datos)
  
  # Guardar resultados
  resultados_supuestos <- rbind(
    resultados_supuestos,
    data.frame(
      Variable        = var,
      Shapiro_W       = round(as.numeric(shapiro_test$statistic), 4),
      Shapiro_p       = round(shapiro_test$p.value, 4),
      Normalidad_OK   = shapiro_test$p.value > 0.05,
      Levene_F        = round(levene_test$`F value`[1], 4),
      Levene_p        = round(levene_test$`Pr(>F)`[1], 4),
      Homogeneidad_OK = levene_test$`Pr(>F)`[1] > 0.05
    )
  )
}

cat("\n===== SUPUESTOS: NORMALIDAD Y HOMOGENEIDAD DE VARIANZAS =====\n")
print(resultados_supuestos)
write.csv(resultados_supuestos, "supuestos_normalidad_homogeneidad.csv", row.names = FALSE)


# ----------------------------------------------------------------------------
# 6-7-8. ANOVA + PRUEBA DE TUKEY (p <= 0.05) + BOXPLOT CON LETRAS EN UNA IMAGEN
# ----------------------------------------------------------------------------

dir.create("graficos_boxplot_tukey", showWarnings = FALSE)

resumen_anova <- data.frame()

for (var in variables) {
  
  # Crear la fórmula correctamente
  formula_var <- as.formula(
    paste0("`", var, "` ~ Tratamientos")
  )
  
  #-------------------- ANOVA --------------------
  modelo <- aov(formula_var, data = datos)
  
  anova_tab <- summary(modelo)
  
  p_anova <- anova_tab[[1]]$`Pr(>F)`[1]
  
  cat("\n==============================\n")
  cat("ANOVA para:", var, "\n")
  cat("==============================\n")
  
  print(anova_tab)
  
  resumen_anova <- rbind(
    resumen_anova,
    data.frame(
      Variable = var,
      F_valor = round(anova_tab[[1]]$`F value`[1],4),
      p_valor = round(p_anova,4),
      Significativo = ifelse(p_anova <= 0.05,"Sí","No")
    )
  )
  
  #-------------------- TUKEY --------------------
  tukey <- agricolae::HSD.test(
    modelo,
    "Tratamientos",
    alpha = 0.05,
    group = TRUE
  )
  
  letras_df <- tukey$groups
  letras_df$Tratamientos <- rownames(letras_df)
  
  names(letras_df)[1] <- "media"
  
  cat("\nLetras de Tukey\n")
  
  print(letras_df)
  
  #-------------------- POSICIÓN DE LAS LETRAS --------------------
  max_y <- datos |>
    dplyr::group_by(Tratamientos) |>
    dplyr::summarise(
      y_max = max(.data[[var]], na.rm = TRUE),
      .groups = "drop"
    )
  
  letras_df <- merge(letras_df, max_y, by="Tratamientos")
  
  letras_df$y_pos <- letras_df$y_max*1.05
  
  #-------------------- BOXPLOT --------------------
  g_box <- ggplot2::ggplot(
    datos,
    ggplot2::aes(
      x = Tratamientos,
      y = .data[[var]],
      fill = Tratamientos
    )
  ) +
    
    ggplot2::geom_boxplot(alpha = 0.70, outlier.shape = NA) +
    
    ggplot2::geom_jitter(
      width = 0.08,
      size = 2,
      alpha = 0.60
    ) +
    
    ggplot2::geom_text(
      data = letras_df,
      ggplot2::aes(
        x = Tratamientos,
        y = y_pos,
        label = groups
      ),
      inherit.aes = FALSE,
      size = 5,
      fontface = "bold"
    ) +
    
    ggplot2::labs(
      title = paste("Boxplot -",var),
      x = "Tratamientos",
      y = var
    ) +
    
    ggplot2::theme_bw() +
    
    ggplot2::theme(
      legend.position = "none"
    )
  
  print(g_box)
  
  ggplot2::ggsave(
    filename = paste0(
      "graficos_boxplot_tukey/boxplot_",
      gsub("[()% ]","",var),
      ".png"
    ),
    plot = g_box,
    width = 6,
    height = 4.5,
    dpi = 300
  )
  
}

cat("\n====================================\n")
cat("RESUMEN GENERAL DEL ANOVA\n")
cat("====================================\n")

print(resumen_anova)
write.csv(resumen_anova, "resumen_anova.csv", row.names = FALSE)

# --- Combinar TODOS los boxplot+Tukey de las 5 variables en UNA sola imagen ---
lista_graficos <- list()

for (var in variables) {
  
  # Crear la fórmula correctamente
  formula_var <- as.formula(
    paste0("`", var, "` ~ Tratamientos")
  )
  
  # ANOVA
  modelo <- aov(formula_var, data = datos)
  
  # Tukey
  tukey <- agricolae::HSD.test(
    modelo,
    "Tratamientos",
    alpha = 0.05,
    group = TRUE
  )
  
  # Letras de Tukey
  letras_df <- tukey$groups
  letras_df$Tratamientos <- rownames(letras_df)
  
  names(letras_df)[1] <- "media"
  
  # Calcular posición de las letras
  max_y <- datos %>%
    dplyr::group_by(Tratamientos) %>%
    dplyr::summarise(
      y_max = max(.data[[var]], na.rm = TRUE),
      .groups = "drop"
    )
  
  letras_df <- merge(letras_df, max_y, by = "Tratamientos")
  
  letras_df$y_pos <- letras_df$y_max * 1.05
  
  # Boxplot
  g <- ggplot2::ggplot(
    datos,
    ggplot2::aes(
      x = Tratamientos,
      y = .data[[var]],
      fill = Tratamientos
    )
  ) +
    ggplot2::geom_boxplot(
      outlier.shape = NA,
      alpha = 0.7
    ) +
    ggplot2::geom_jitter(
      width = 0.08,
      size = 1.5,
      alpha = 0.6
    ) +
    ggplot2::geom_text(
      data = letras_df,
      ggplot2::aes(
        x = Tratamientos,
        y = y_pos,
        label = groups
      ),
      inherit.aes = FALSE,
      size = 4,
      fontface = "bold"
    ) +
    ggplot2::labs(
      title = var,
      x = "Tratamientos",
      y = var
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      legend.position = "none"
    )
  
  lista_graficos[[var]] <- g
}
# patchwork organiza automáticamente todos los boxplots en una sola figura
grafico_combinado <- wrap_plots(lista_graficos, ncol = 2) +
  plot_annotation(title = "Boxplots con prueba de Tukey por variable")

print(grafico_combinado)

ggsave("graficos_boxplot_tukey/boxplots_tukey_TODAS_LAS_VARIABLES.png",
       plot = grafico_combinado, width = 12, height = 10, dpi = 300)


# ----------------------------------------------------------------------------
# 9. ANÁLISIS DE COMPONENTES PRINCIPALES (PCA) Y CORRELACIÓN DE LAS 5 VARIABLES
# ----------------------------------------------------------------------------

dir.create("pca_correlacion", showWarnings = FALSE)

datos_pca <- datos %>% select(all_of(variables)) %>% na.omit()

# --- Matriz y gráfico de correlación ---
matriz_cor <- cor(datos_pca, use = "complete.obs")
cat("\n===== MATRIZ DE CORRELACIÓN =====\n")
print(round(matriz_cor, 3))

png("pca_correlacion/matriz_correlacion.png", width = 1600, height = 1600, res = 200)
corrplot(matriz_cor, method = "color", type = "upper",
         addCoef.col = "black", tl.col = "black", tl.srt = 45,
         title = "Correlación entre variables", mar = c(0, 0, 2, 0))
dev.off()

# --- PCA ---
pca_res <- PCA(datos_pca, graph = FALSE)

# Varianza explicada
cat("\n===== VARIANZA EXPLICADA POR COMPONENTE =====\n")
print(pca_res$eig)

# Gráfico de variables (círculo de correlación)
g_pca_var <- fviz_pca_var(pca_res, col.var = "contrib",
                          gradient.cols = c("blue", "yellow", "red"),
                          repel = TRUE,
                          title = "PCA - Variables")

# Gráfico de individuos coloreados por tratamiento
g_pca_ind <- fviz_pca_ind(pca_res, habillage = datos$Tratamientos[complete.cases(datos %>% select(all_of(variables)))],
                          addEllipses = TRUE, repel = TRUE,
                          title = "PCA - Individuos por tratamientos")

print(g_pca_var)
print(g_pca_ind)

ggsave("pca_correlacion/pca_variables.png", plot = g_pca_var, width = 6, height = 5, dpi = 300)
ggsave("pca_correlacion/pca_individuos.png", plot = g_pca_ind, width = 6, height = 5, dpi = 300)

# Gráfico combinado PCA (variables + individuos) en una sola imagen
g_pca_combinado <- g_pca_var + g_pca_ind
print(g_pca_combinado)
ggsave("pca_correlacion/pca_combinado.png", plot = g_pca_combinado,
       width = 12, height = 5.5, dpi = 300)


# ----------------------------------------------------------------------------
# 10. GRÁFICOS DE BARRAS CON LETRAS ESTADÍSTICAS DE TUKEY (a = mayor media)
# ----------------------------------------------------------------------------
# Barras de media +/- error estándar (SE) por tratamiento, con la letra de
# Tukey encima de cada barra. La letra "a" corresponde siempre al tratamiento
# con la media más alta, igual que en los boxplots.

dir.create("graficos_barras_tukey", showWarnings = FALSE)

lista_barras <- list()

for (var in variables) {
  
  # Crear la fórmula correctamente
  formula_var <- as.formula(
    paste0("`", var, "` ~ Tratamientos")
  )
  
  # ANOVA
  modelo <- aov(formula_var, data = datos)
  
  # Tukey
  tukey <- agricolae::HSD.test(
    modelo,
    "Tratamientos",
    alpha = 0.05,
    group = TRUE
  )
  
  # Letras de Tukey
  letras_df <- tukey$groups
  letras_df$Tratamientos <- rownames(letras_df)
  names(letras_df)[1] <- "media_tukey"
  
  # Resumen estadístico
  resumen_barras <- datos %>%
    dplyr::group_by(Tratamientos) %>%
    dplyr::summarise(
      media = mean(.data[[var]], na.rm = TRUE),
      sd    = sd(.data[[var]], na.rm = TRUE),
      n     = sum(!is.na(.data[[var]])),
      se    = sd / sqrt(n),
      .groups = "drop"
    )
  
  # Unir letras
  resumen_barras <- merge(
    resumen_barras,
    letras_df[, c("Tratamientos", "groups")],
    by = "Tratamientos"
  )
  
  # Posición de las letras
  resumen_barras$y_pos <-
    resumen_barras$media +
    resumen_barras$se +
    max(resumen_barras$media, na.rm = TRUE) * 0.05
  
  cat("\n--------------------------------------\n")
  cat("Variable:", var, "\n")
  print(resumen_barras)
  
  # Gráfico
  g_barra <- ggplot2::ggplot(
    resumen_barras,
    ggplot2::aes(
      x = Tratamientos,
      y = media,
      fill = Tratamientos
    )
  ) +
    ggplot2::geom_col(
      width = 0.60,
      colour = "black",
      alpha = 0.85
    ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(
        ymin = media - se,
        ymax = media + se
      ),
      width = 0.15
    ) +
    ggplot2::geom_text(
      ggplot2::aes(
        y = y_pos,
        label = groups
      ),
      size = 5,
      fontface = "bold"
    ) +
    ggplot2::labs(
      title = paste("Gráfico de barras -", var),
      x = "Tratamientos",
      y = paste("Media de", var)
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      legend.position = "none"
    )
  
  print(g_barra)
  
  ggplot2::ggsave(
    filename = paste0(
      "graficos_barras_tukey/barras_",
      gsub("[()% ]", "", var),
      ".png"
    ),
    plot = g_barra,
    width = 6,
    height = 4.5,
    dpi = 300
  )
  
  lista_barras[[var]] <- g_barra
}
# --- Combinar TODOS los gráficos de barras de las 5 variables en UNA sola imagen ---
grafico_barras_combinado <- wrap_plots(lista_barras, ncol = 2) +
  plot_annotation(title = "Gráficos de barras con prueba de Tukey por variable")

print(grafico_barras_combinado)

ggsave("graficos_barras_tukey/barras_tukey_TODAS_LAS_VARIABLES.png",
       plot = grafico_barras_combinado, width = 12, height = 10, dpi = 300)


# ----------------------------------------------------------------------------
# FIN DEL SCRIPT
# Archivos generados:
#   - graficos_exploratorios/            (puntos por réplica)
#   - graficos_boxplot_tukey/             (boxplot + letras Tukey, individual y combinado)
#   - graficos_barras_tukey/              (barras + letras Tukey, individual y combinado)
#   - pca_correlacion/                    (correlación y PCA)
#   - supuestos_normalidad_homogeneidad.csv
#   - resumen_anova.csv
# ---------------------------------------------------------------------------

