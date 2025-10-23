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