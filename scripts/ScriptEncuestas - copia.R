# ============================================================
# ANÁLISIS ESTADÍSTICO COMPLETO - INFERENCIA ESTADÍSTICA
# Proyecto: Relación entre entrenamiento físico y sueño
# Universidad Icesi - 2025
# ============================================================

#  LIBRERÍAS NECESARIAS
library(readr)
library(dplyr)
library(ggplot2)
library(car)
library(agricolae)
library(rstatix)
library(nortest)
library(tidyr)
library(kableExtra)
library(moments)

# ============================================================
#  IMPORTACIÓN Y LIMPIEZA DE DATOS
# ============================================================

# Importar datos
datos <- read_csv("data/Encuesta - Inferencia Estadística.csv")

# Renombrar columnas
colnames(datos) <- c("Fecha", "Facultad", "Sexo", "Frecuencia", "Duracion", "Sueno")

# Limpieza y transformación de datos
datos <- datos %>%
  mutate(
    Frecuencia = as.numeric(gsub("[^0-9.]", "", Frecuencia)),
    Duracion = as.numeric(gsub("[^0-9.]", "", Duracion)),
    Sueno = as.numeric(gsub("[^0-9.]", "", Sueno)),
    Facultad = as.factor(Facultad),
    Sexo = as.factor(Sexo),
    # Variables derivadas
    Entrenamiento_total = Frecuencia * Duracion,
    Sueno_semanal = Sueno * 5,  # Horas de sueño semanal (entre semana)
    # Categorización
    Categoria_entrenamiento = case_when(
      Frecuencia == 0 ~ "Sedentario",
      Frecuencia <= 2 ~ "Poco activo",
      Frecuencia <= 4 ~ "Moderado",
      TRUE ~ "Muy activo"
    ),
    Categoria_sueno = case_when(
      Sueno < 6 ~ "Deficitario",
      Sueno <= 7 ~ "Adecuado",
      TRUE ~ "Óptimo"
    )
  )

# ============================================================
# 2️⃣ DETECCIÓN Y MANEJO DE VALORES ATÍPICOS
# ============================================================

cat("🔍 DETECCIÓN DE VALORES ATÍPICOS\n")
cat("================================\n")

# Función para identificar outliers
identificar_outliers <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  inferior <- Q1 - 1.5 * IQR
  superior <- Q3 + 1.5 * IQR
  which(x < inferior | x > superior)
}

# Outliers en frecuencia de entrenamiento
outliers_frecuencia <- identificar_outliers(datos$Frecuencia)
cat("Outliers en frecuencia:", length(outliers_frecuencia), "\n")

# Outliers en duración
outliers_duracion <- identificar_outliers(datos$Duracion)
cat("Outliers en duración:", length(outliers_duracion), "\n")

# Outliers en sueño
outliers_sueno <- identificar_outliers(datos$Sueno)
cat("Outliers en sueño:", length(outliers_sueno), "\n")

# Outliers en entrenamiento total
outliers_entrenamiento_total <- identificar_outliers(datos$Entrenamiento_total)
cat("Outliers en entrenamiento total:", length(outliers_entrenamiento_total), "\n")

# Mostrar outliers específicos
if (length(outliers_entrenamiento_total) > 0) {
  cat("\n DATOS ATÍPICOS IDENTIFICADOS:\n")
  print(datos[outliers_entrenamiento_total, c("Facultad", "Sexo", "Frecuencia", "Duracion", "Entrenamiento_total", "Sueno")])
}

# ============================================================
#  ESTADÍSTICA DESCRIPTIVA COMPLETA
# ============================================================

cat("\n ESTADÍSTICA DESCRIPTIVA\n")
cat("=========================\n")

# Resumen general
resumen_general <- datos %>%
  summarise(
    n = n(),
    Media_sueno = mean(Sueno, na.rm = TRUE),
    SD_sueno = sd(Sueno, na.rm = TRUE),
    Media_frecuencia = mean(Frecuencia, na.rm = TRUE),
    SD_frecuencia = sd(Frecuencia, na.rm = TRUE),
    Media_duracion = mean(Duracion, na.rm = TRUE),
    SD_duracion = sd(Duracion, na.rm = TRUE),
    Media_entrenamiento_total = mean(Entrenamiento_total, na.rm = TRUE),
    SD_entrenamiento_total = sd(Entrenamiento_total, na.rm = TRUE)
  )

print(resumen_general)

# Estadísticas por sexo
cat("\n ESTADÍSTICAS POR SEXO:\n")
estadisticas_sexo <- datos %>%
  group_by(Sexo) %>%
  summarise(
    n = n(),
    Media_sueno = mean(Sueno, na.rm = TRUE),
    SD_sueno = sd(Sueno, na.rm = TRUE),
    Media_entrenamiento_total = mean(Entrenamiento_total, na.rm = TRUE),
    SD_entrenamiento_total = sd(Entrenamiento_total, na.rm = TRUE)
  )
print(estadisticas_sexo)

# Estadísticas por facultad
cat("\n ESTADÍSTICAS POR FACULTAD:\n")
estadisticas_facultad <- datos %>%
  group_by(Facultad) %>%
  summarise(
    n = n(),
    Media_sueno = mean(Sueno, na.rm = TRUE),
    SD_sueno = sd(Sueno, na.rm = TRUE),
    Media_entrenamiento_total = mean(Entrenamiento_total, na.rm = TRUE),
    SD_entrenamiento_total = sd(Entrenamiento_total, na.rm = TRUE)
  )
print(estadisticas_facultad)

# ============================================================
#  ANÁLISIS DE NORMALIDAD
# ============================================================

cat("\n PRUEBAS DE NORMALIDAD\n")
cat("=======================\n")

variables <- c("Sueno", "Frecuencia", "Duracion", "Entrenamiento_total")

for (var in variables) {
  cat("\nVariable:", var, "\n")
  
  # Test de Shapiro-Wilk
  shapiro_test <- shapiro.test(datos[[var]])
  cat("Shapiro-Wilk p-value:", shapiro_test$p.value, "\n")
  
  # Test de Anderson-Darling
  ad_test <- ad.test(datos[[var]])
  cat("Anderson-Darling p-value:", ad_test$p.value, "\n")
  
  # Asimetría y curtosis
  asimetria <- skewness(datos[[var]], na.rm = TRUE)
  curtosis <- kurtosis(datos[[var]], na.rm = TRUE)
  cat("Asimetría:", round(asimetria, 3), "Curtosis:", round(curtosis, 3), "\n")
}

# ============================================================
#  VISUALIZACIONES MEJORADAS
# ============================================================

# Configuración general de ggplot
theme_set(theme_minimal())

# 5.1 Distribuciones principales
p1 <- ggplot(datos, aes(x = Sueno)) +
  geom_histogram(aes(y = ..density..), binwidth = 0.5, fill = "skyblue", alpha = 0.7) +
  geom_density(alpha = 0.5, fill = "blue") +
  labs(title = "Distribución de Horas de Sueño Nocturno",
       x = "Horas de sueño", y = "Densidad") +
  geom_vline(xintercept = 7, linetype = "dashed", color = "red") +
  annotate("text", x = 7, y = 0.3, label = "Recomendado: 7h", color = "red")

p2 <- ggplot(datos, aes(x = Entrenamiento_total)) +
  geom_histogram(aes(y = ..density..), binwidth = 50, fill = "lightgreen", alpha = 0.7) +
  geom_density(alpha = 0.5, fill = "darkgreen") +
  labs(title = "Distribución del Tiempo Total de Entrenamiento Semanal",
       x = "Minutos de entrenamiento semanal", y = "Densidad")

# 5.2 Boxplots comparativos
p3 <- ggplot(datos, aes(x = Sexo, y = Sueno, fill = Sexo)) +
  geom_boxplot(alpha = 0.7) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "red") +
  labs(title = "Horas de Sueño por Sexo", y = "Horas de sueño", x = "Sexo") +
  scale_fill_brewer(palette = "Set2")

p4 <- ggplot(datos, aes(x = Facultad, y = Sueno, fill = Facultad)) +
  geom_boxplot(alpha = 0.7) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "red") +
  labs(title = "Horas de Sueño por Facultad", y = "Horas de sueño", x = "Facultad") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_fill_brewer(palette = "Set3")

# 5.3 Relación entre variables
p5 <- ggplot(datos, aes(x = Entrenamiento_total, y = Sueno)) +
  geom_point(aes(color = Sexo, shape = Facultad), alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(title = "Relación entre Entrenamiento Físico y Horas de Sueño",
       x = "Minutos de entrenamiento semanal", y = "Horas de sueño") +
  scale_color_brewer(palette = "Set1")

# Mostrar gráficos
print(p1)
print(p2)
print(p3)
print(p4)
print(p5)

# ============================================================
#  PRUEBAS DE HIPÓTESIS INFERENCIALES
# ============================================================

cat("\n PRUEBAS DE HIPÓTESIS INFERENCIALES\n")
cat("====================================\n")

# 6.1 Prueba t de una muestra (¿duermen menos de 7h/día?)
cat("\n PRUEBA T DE UNA MUESTRA - HORAS DE SUEÑO\n")
t_test_una_muestra <- t.test(datos$Sueno, mu = 7, alternative = "two.sided")
print(t_test_una_muestra)

# 6.2 Prueba t de dos muestras (hombres vs mujeres)
cat("\nPRUEBA T DE DOS MUESTRAS - SUEÑO POR SEXO\n")
t_test_dos_muestras <- t.test(Sueno ~ Sexo, data = datos, var.equal = TRUE)
print(t_test_dos_muestras)


# Test de varianzas
cat("\n TEST DE VARIANZAS (Levene)\n")
levene_sueno_sexo <- leveneTest(Sueno ~ Sexo, data = datos)
print(levene_sueno_sexo)

# 6.3 ANOVA - comparación entre facultades
cat("\n ANOVA - HORAS DE SUEÑO POR FACULTAD\n")
anova_model <- aov(Sueno ~ Facultad, data = datos)
summary_anova <- summary(anova_model)
print(summary_anova)

# Verificación de supuestos del ANOVA
cat("\n VERIFICACIÓN DE SUPUESTOS DEL ANOVA\n")

# Normalidad de residuos
cat("Normalidad de residuos (Shapiro-Wilk):\n")
shapiro_anova <- shapiro.test(residuals(anova_model))
print(shapiro_anova)

# Homogeneidad de varianzas
cat("\nHomogeneidad de varianzas (Levene):\n")
levene_anova <- leveneTest(Sueno ~ Facultad, data = datos)
print(levene_anova)


# Test post-hoc según homogeneidad de varianzas
if (levene_anova$`Pr(>F)`[1] > 0.05) {
  cat("\n TEST POST-HOC (LSD) - VARIANZAS HOMOGÉNEAS\n")
  posthoc_lsd <- LSD.test(anova_model, "Facultad", console = TRUE)
} else {
  cat("\n TEST POST-HOC (Games-Howell) - VARIANZAS NO HOMOGÉNEAS\n")
  posthoc_gh <- games_howell_test(datos, Sueno ~ Facultad)
  print(posthoc_gh)
}

# 6.4 Correlación entre entrenamiento y sueño
cat("\n CORRELACIÓN ENTRE ENTRENAMIENTO Y SUEÑO\n")
cor_test <- cor.test(datos$Entrenamiento_total, datos$Sueno, 
                     method = "pearson", use = "complete.obs")
print(cor_test)

# ============================================================
# ️MODELO DE REGRESIÓN LINEAL
# ============================================================

cat("\n MODELO DE REGRESIÓN LINEAL\n")
cat("=============================\n")

modelo_regresion <- lm(Sueno ~ Entrenamiento_total, data = datos)
summary_modelo <- summary(modelo_regresion)
print(summary_modelo)

# Diagnóstico del modelo
cat("\n DIAGNÓSTICO DEL MODELO DE REGRESIÓN\n")

# Gráficos de diagnóstico
par(mfrow = c(2, 2), mar = c(3, 3, 2, 1))
plot(modelo_regresion)
par(mfrow = c(1, 1))


# Test de normalidad de residuos
cat("\nNormalidad de residuos del modelo:\n")
shapiro_residuos <- shapiro.test(residuals(modelo_regresion))
print(shapiro_residuos)

# ============================================================
#  ANÁLISIS ADICIONALES Y EXPLORATORIOS
# ============================================================

cat("\n ANÁLISIS EXPLORATORIOS ADICIONALES\n")
cat("====================================\n")

# 8.1 Relación entre frecuencia y duración del entrenamiento
cat("\n RELACIÓN ENTRE FRECUENCIA Y DURACIÓN DEL ENTRENAMIENTO\n")
cor_frec_duracion <- cor.test(datos$Frecuencia, datos$Duracion, 
                              method = "pearson", use = "complete.obs")
print(cor_frec_duracion)

p6 <- ggplot(datos, aes(x = Frecuencia, y = Duracion)) +
  geom_jitter(aes(color = Sexo), alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", color = "black") +
  labs(title = "Relación entre Frecuencia y Duración del Entrenamiento",
       x = "Frecuencia semanal (veces)", y = "Duración por sesión (minutos)") +
  scale_color_brewer(palette = "Set1")

print(p6)

# 8.2 Análisis de estudiantes sedentarios vs activos
cat("\n ANÁLISIS SEDENTARIOS VS ACTIVOS\n")
analisis_actividad <- datos %>%
  group_by(Categoria_entrenamiento) %>%
  summarise(
    n = n(),
    Media_sueno = mean(Sueno, na.rm = TRUE),
    SD_sueno = sd(Sueno, na.rm = TRUE),
    Proporcion = n() / nrow(datos) * 100
  )
print(analisis_actividad)

# 8.3 ANOVA de dos vías (Sexo * Facultad)
cat("\n ANOVA DE DOS VÍAS (SEXO * FACULTAD)\n")
anova_dos_vias <- aov(Sueno ~ Sexo * Facultad, data = datos)
summary_anova_dos_vias <- summary(anova_dos_vias)
print(summary_anova_dos_vias)

# ============================================================
#  RESUMEN EJECUTIVO DE RESULTADOS
# ============================================================

cat("\n RESUMEN EJECUTIVO DE RESULTADOS\n")
cat("==================================\n")

cat("• Tamaño de muestra final:", nrow(datos), "estudiantes\n")
cat("• Horas de sueño promedio:", round(mean(datos$Sueno, na.rm = TRUE), 2), "horas\n")
cat("• Entrenamiento semanal promedio:", round(mean(datos$Entrenamiento_total, na.rm = TRUE), 2), "minutos\n")
cat("• Correlación entrenamiento-sueño:", round(cor_test$estimate, 3), "\n")
cat("• Significancia correlación:", ifelse(cor_test$p.value < 0.05, "SIGNIFICATIVA", "No significativa"), "\n")
cat("• Diferencias por sexo (sueño):", ifelse(t_test_dos_muestras$p.value < 0.05, "SIGNIFICATIVAS", "No significativas"), "\n")
cat("• Diferencias por facultad (sueño):", ifelse(summary_anova[[1]]$`Pr(>F)`[1] < 0.05, "SIGNIFICATIVAS", "No significativas"), "\n")

# ============================================================
# EXPORTACIÓN DE RESULTADOS
# ============================================================

# Guardar datos limpios
write_csv(datos, "data/datos_limpios_analisis_completo.csv")

# Guardar resumen de resultados
resultados <- list(
  Resumen_general = resumen_general,
  T_test_una_muestra = t_test_una_muestra,
  T_test_dos_muestras = t_test_dos_muestras,
  ANOVA = summary_anova,
  Correlacion = cor_test,
  Regresion = summary_modelo
)

saveRDS(resultados, "resultados_analisis_completo.rds")

cat("\n ANÁLISIS COMPLETADO EXITOSAMENTE\n")
cat("   Archivos guardados:\n")
cat("   - datos_limpios_analisis_completo.csv\n")
cat("   - resultados_analisis_completo.rds\n")

# ============================================================
# FIN DEL SCRIPT MEJORADO
# ============================================================

















# ============================================================
#  VERIFICACIÓN DE SUPUESTOS DEL MODELO DE REGRESIÓN
# ============================================================

cat("\n VERIFICACIÓN DE SUPUESTOS DEL MODELO DE REGRESIÓN\n")
cat("===================================================\n")

residuos <- residuals(modelo_regresion)

# ------------------------------------------------------------
# 1. Homogeneidad de varianzas -> Breusch-Pagan
# ------------------------------------------------------------
cat("\nPrueba de Breusch-Pagan (Homogeneidad de varianzas):\n")
library(lmtest)
bp_test <- bptest(modelo_regresion)
print(bp_test)

cat("\nHipótesis:\n")
cat("H0: Los residuos tienen varianzas homogéneas\n")
cat("H1: Los residuos NO tienen varianzas homogéneas\n")
cat("Vp =", round(bp_test$p.value, 4), "\n")

if (bp_test$p.value > 0.05) {
  cat("Decisión: Acepto H0\n")
  cat("Conclusión: Los residuos tienen varianzas homogéneas\n")
} else {
  cat("Decisión: Rechazo H0\n")
  cat("Conclusión: Los residuos NO tienen varianzas homogéneas\n")
}

# ------------------------------------------------------------
# 2. Normalidad -> Shapiro-Wilk
# ------------------------------------------------------------
cat("\nPrueba de Shapiro-Wilk (Normalidad):\n")
sw_test <- shapiro.test(residuos)
print(sw_test)

cat("\nHipótesis:\n")
cat("H0: Los residuos tienen distribución normal\n")
cat("H1: Los residuos NO tienen distribución normal\n")
cat("Vp =", round(sw_test$p.value, 4), "\n")

if (sw_test$p.value > 0.05) {
  cat("Decisión: Acepto H0\n")
  cat("Conclusión: Los residuos tienen distribución normal\n")
} else {
  cat("Decisión: Rechazo H0\n")
  cat("Conclusión: Los residuos NO tienen distribución normal\n")
}

# ------------------------------------------------------------
# 3. Independencia -> Durbin-Watson
# ------------------------------------------------------------
cat("\nPrueba de Durbin-Watson (Independencia de errores):\n")
library(lmtest)
dw_test <- dwtest(modelo_regresion)
print(dw_test)

cat("\nHipótesis:\n")
cat("H0: Los residuos son independientes\n")
cat("H1: Los residuos NO son independientes\n")
cat("Vp =", round(dw_test$p.value, 4), "\n")

if (dw_test$p.value > 0.05) {
  cat("Decisión: Acepto H0\n")
  cat("Conclusión: Los residuos son independientes; no hay autocorrelación\n")
} else {
  cat("Decisión: Rechazo H0\n")
  cat("Conclusión: Los residuos NO son independientes (hay autocorrelación)\n")
}

# ============================================================
# FIN DE LA VERIFICACIÓN DE SUPUESTOS
# ============================================================





















set.seed(123)

# Filtrar datos válidos
datos_validos <- datos %>%
  filter(!is.na(Entrenamiento_total), !is.na(Sueno))

# Seleccionar 4 personas reales
muestra <- datos_validos %>% sample_n(4)

cat("\nPersonas seleccionadas:\n")
print(muestra[, c("Entrenamiento_total", "Sueno")])

# Predicciones
nuevos_datos <- data.frame(
  Entrenamiento_total = muestra$Entrenamiento_total
)

pred_puntual <- predict(modelo_regresion, nuevos_datos)

IC_media <- predict(modelo_regresion, nuevos_datos,
                    interval = "confidence", level = 0.95)

IP_individual <- predict(modelo_regresion, nuevos_datos,
                         interval = "prediction", level = 0.95)

resultado_validacion <- data.frame(
  Entrenamiento_total = muestra$Entrenamiento_total,
  Real = muestra$Sueno,
  Prediccion = pred_puntual,
  IC_Lower = IC_media[, "lwr"],
  IC_Upper = IC_media[, "upr"],
  PI_Lower = IP_individual[, "lwr"],
  PI_Upper = IP_individual[, "upr"]
)

cat("\nRESULTADO DE VALIDACIÓN CON DATOS REALES:\n")
print(resultado_validacion)



















# --- 1. Preparación de la muestra de 4 personas reales ---

set.seed(123)

# Filtrar datos válidos
datos_validos <- datos %>%
  filter(!is.na(Entrenamiento_total), !is.na(Sueno))

# Seleccionar 4 personas reales
muestra <- datos_validos %>% sample_n(4)

cat("\nPersonas seleccionadas:\n")
print(muestra[, c("Entrenamiento_total", "Sueno")])

# --- 2. Predicciones con el modelo ya ajustado ---

nuevos_datos <- data.frame(
  Entrenamiento_total = muestra$Entrenamiento_total
)

# Predicción puntual
pred_puntual <- predict(modelo_regresion, nuevos_datos)

# Intervalo de confianza (media poblacional)
IC_media <- predict(
  modelo_regresion,
  nuevos_datos,
  interval = "confidence",
  level = 0.95
)

# Intervalo de predicción (individuos)
IP_individual <- predict(
  modelo_regresion,
  nuevos_datos,
  interval = "prediction",
  level = 0.95
)

# --- 3. Construcción de la tabla final ---

resultado_validacion <- data.frame(
  Entrenamiento_total = muestra$Entrenamiento_total,
  Real = muestra$Sueno,
  Prediccion = pred_puntual,
  IC_Lower = IC_media[, "lwr"],
  IC_Upper = IC_media[, "upr"],
  PI_Lower = IP_individual[, "lwr"],
  PI_Upper = IP_individual[, "upr"]
)

cat("\nRESULTADO DE VALIDACIÓN CON DATOS REALES:\n")
print(resultado_validacion)









library(ggplot2)

# Suponiendo que tu data frame se llama "datos"
# y tus variables son:
#   Entrenamiento_total  (X)
#   Sueno                (Y)

ggplot(datos, aes(x = Entrenamiento_total, y = Sueno)) +
  geom_point(color = "steelblue", size = 2) +                       # puntos
  geom_smooth(method = "lm", se = TRUE, color = "red", linewidth = 1.1) +   # recta + IC
  labs(
    title = "Relación entre Entrenamiento Total y Horas de Sueño",
    x = "Entrenamiento total (minutos por semana)",
    y = "Horas de sueño por noche"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )















# ==========================================
# COMPARACIÓN AUTOMÁTICA DE MODELOS
# ==========================================

library(dplyr)
library(MASS)

# ------------------------------
# 1. LIMPIEZA DE OUTLIERS
# ------------------------------
datos_limpios <- datos %>% 
  filter(
    between(Entrenamiento_total,
            quantile(Entrenamiento_total, .05),
            quantile(Entrenamiento_total, .95))
  )

# ------------------------------
# 2. AJUSTE DE MODELOS
# ------------------------------

# Modelo lineal
m_lineal <- lm(Sueno ~ Entrenamiento_total, data = datos)

# Modelo lineal sin outliers
m_lineal_clean <- lm(Sueno ~ Entrenamiento_total, data = datos_limpios)

# Modelo cuadrático
m_quad <- lm(Sueno ~ Entrenamiento_total + I(Entrenamiento_total^2), data = datos)

# Modelo logX
m_logX <- lm(Sueno ~ log(Entrenamiento_total + 1), data = datos)

# Modelo logY
m_logY <- lm(log(Sueno) ~ Entrenamiento_total, data = datos)

# Modelo robusto
m_robust <- rlm(Sueno ~ Entrenamiento_total, data = datos)

# Modelo múltiple (si hay variables extra)
if("Sexo" %in% names(datos) && "Facultad" %in% names(datos)) {
  m_multiple <- lm(Sueno ~ Entrenamiento_total + Sexo + Facultad, data = datos)
} else {
  m_multiple <- NA
}

# ------------------------------
# 3. EXTRAER R² DE CADA MODELO
# ------------------------------
r2 <- function(modelo) {
  if (is.na(modelo)[1]) return(NA)
  if ("rlm" %in% class(modelo)) {
    # R2 para modelos robustos (pseudo R2)
    return(1 - modelo$s/modelo$wresid)
  } else {
    return(summary(modelo)$r.squared)
  }
}

resultados <- data.frame(
  Modelo = c(
    "Lineal (original)",
    "Lineal sin outliers",
    "Cuadrático",
    "Log(X)",
    "Log(Y)",
    "Robusto",
    "Múltiple"
  ),
  R2 = c(
    r2(m_lineal),
    r2(m_lineal_clean),
    r2(m_quad),
    r2(m_logX),
    r2(m_logY),
    r2(m_robust),
    ifelse(is.na(m_multiple)[1], NA, r2(m_multiple))
  )
)

# ------------------------------
# 4. MOSTRAR RESULTADOS
# ------------------------------
cat("\n===== COMPARACIÓN FINAL DE R² =====\n")
print(resultados)

















# ============================================================
# PRUEBAS DE HIPÓTESIS DE 1 Y 2 MUESTRAS
# ============================================================

cat("\n🔬 PRUEBAS DE HIPÓTESIS DE 1 MUESTRA\n")
cat("====================================\n")

# 1.1 Prueba de una muestra - Sueño vs 7 horas
cat("\n1. SUENO vs 7 HORAS (RECOMENDACIÓN)\n")
t_test_sueno <- t.test(datos$Sueno, mu = 7, alternative = "two.sided")
print(t_test_sueno)

cat("H₀: μ_sueño = 7 horas\n")
cat("H₁: μ_sueño ≠ 7 horas\n")
cat("Decisión:", ifelse(t_test_sueno$p.value < 0.05, "RECHAZAR H₀", "NO RECHAZAR H₀"), "\n")
cat("Conclusión: El sueño promedio", 
    ifelse(t_test_sueno$p.value < 0.05, "ES", "NO ES"), 
    "significativamente diferente de 7 horas\n")

# 1.2 Prueba de una muestra - Entrenamiento vs 150 minutos
cat("\n2. ENTRENAMIENTO vs 150 MINUTOS (RECOMENDACIÓN OMS)\n")
t_test_entrenamiento <- t.test(datos$Entrenamiento_total, mu = 150, alternative = "two.sided")
print(t_test_entrenamiento)

cat("H₀: μ_entrenamiento = 150 minutos\n")
cat("H₁: μ_entrenamiento ≠ 150 minutos\n")
cat("Decisión:", ifelse(t_test_entrenamiento$p.value < 0.05, "RECHAZAR H₀", "NO RECHAZAR H₀"), "\n")
cat("Conclusión: El entrenamiento promedio", 
    ifelse(t_test_entrenamiento$p.value < 0.05, "ES", "NO ES"), 
    "significativamente diferente de 150 minutos\n")

cat("\n🔬 PRUEBAS DE HIPÓTESIS DE 2 MUESTRAS\n")
cat("=====================================\n")

# 2.1 Prueba de dos muestras - Sueño por sexo
cat("\n1. SUENO POR SEXO (HOMBRES vs MUJERES)\n")
t_test_sexo_sueno <- t.test(Sueno ~ Sexo, data = datos, var.equal = TRUE)
print(t_test_sexo_sueno)

cat("H₀: μ_sueño_hombres = μ_sueño_mujeres\n")
cat("H₁: μ_sueño_hombres ≠ μ_sueño_mujeres\n")
cat("Decisión:", ifelse(t_test_sexo_sueno$p.value < 0.05, "RECHAZAR H₀", "NO RECHAZAR H₀"), "\n")
cat("Conclusión:", 
    ifelse(t_test_sexo_sueno$p.value < 0.05, 
           "EXISTEN diferencias significativas en sueño por sexo", 
           "NO existen diferencias significativas en sueño por sexo"), "\n")

# 2.2 Prueba de dos muestras - Entrenamiento por sexo
cat("\n2. ENTRENAMIENTO POR SEXO (HOMBRES vs MUJERES)\n")
t_test_sexo_entrenamiento <- t.test(Entrenamiento_total ~ Sexo, data = datos, var.equal = TRUE)
print(t_test_sexo_entrenamiento)

cat("H₀: μ_entrenamiento_hombres = μ_entrenamiento_mujeres\n")
cat("H₁: μ_entrenamiento_hombres ≠ μ_entrenamiento_mujeres\n")
cat("Decisión:", ifelse(t_test_sexo_entrenamiento$p.value < 0.05, "RECHAZAR H₀", "NO RECHAZAR H₀"), "\n")
cat("Conclusión:", 
    ifelse(t_test_sexo_entrenamiento$p.value < 0.05, 
           "EXISTEN diferencias significativas en entrenamiento por sexo", 
           "NO existen diferencias significativas en entrenamiento por sexo"), "\n")

# 2.3 Prueba de dos muestras - Sueño por nivel de actividad
cat("\n3. SUENO POR NIVEL DE ACTIVIDAD\n")

# Crear variable binaria de actividad
datos <- datos %>%
  mutate(Es_activo = ifelse(Entrenamiento_total > 0, "Activo", "Sedentario"))

t_test_actividad_sueno <- t.test(Sueno ~ Es_activo, data = datos, var.equal = TRUE)
print(t_test_actividad_sueno)

cat("H₀: μ_sueño_activos = μ_sueño_sedentarios\n")
cat("H₁: μ_sueño_activos ≠ μ_sueño_sedentarios\n")
cat("Decisión:", ifelse(t_test_actividad_sueno$p.value < 0.05, "RECHAZAR H₀", "NO RECHAZAR H₀"), "\n")
cat("Conclusión:", 
    ifelse(t_test_actividad_sueno$p.value < 0.05, 
           "EXISTEN diferencias significativas en sueño entre activos y sedentarios", 
           "NO existen diferencias significativas en sueño entre activos y sedentarios"), "\n")

