# ============================================================
# 🔹 ANÁLISIS COMPARATIVO: PRUEBA PILOTO vs MUESTRA COMPLETA
# Proyecto: Relación entre entrenamiento físico y sueño
# Universidad Icesi - 2025
# ============================================================

# 🧩 LIBRERÍAS NECESARIAS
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
library(gridExtra)

# ============================================================
# 1️⃣ IMPORTACIÓN Y PREPARACIÓN DE DATOS
# ============================================================

# Importar datos
datos <- read_csv("data/Encuesta - Inferencia Estadística.csv")

# Renombrar columnas
colnames(datos) <- c("Fecha", "Facultad", "Sexo", "Frecuencia", "Duracion", "Sueno")

# Limpieza y transformación
datos <- datos %>%
  mutate(
    Frecuencia = as.numeric(gsub("[^0-9.]", "", Frecuencia)),
    Duracion = as.numeric(gsub("[^0-9.]", "", Duracion)),
    Sueno = as.numeric(gsub("[^0-9.]", "", Sueno)),
    Facultad = as.factor(Facultad),
    Sexo = as.factor(Sexo),
    Entrenamiento_total = Frecuencia * Duracion,
    Sueno_semanal = Sueno * 5,
    # Identificar si es prueba piloto o muestra completa
    Tipo_muestra = ifelse(row_number() <= 30, "Prueba Piloto", "Muestra Completa"),
    Tipo_muestra = factor(Tipo_muestra, levels = c("Prueba Piloto", "Muestra Completa"))
  )

# Separar en dos conjuntos
prueba_piloto <- datos %>% filter(Tipo_muestra == "Prueba Piloto")
muestra_completa <- datos

# ============================================================
#  COMPARACIÓN ESTADÍSTICA ENTRE MUESTRAS
# ============================================================

cat(" COMPARACIÓN: PRUEBA PILOTO vs MUESTRA COMPLETA\n")
cat("================================================\n")

# Función para estadísticas descriptivas comparativas
estadisticas_comparativas <- function(datos1, datos2, nombre1, nombre2) {
  data.frame(
    Muestra = c(nombre1, nombre2),
    n = c(nrow(datos1), nrow(datos2)),
    Media_sueno = c(mean(datos1$Sueno, na.rm = TRUE), mean(datos2$Sueno, na.rm = TRUE)),
    SD_sueno = c(sd(datos1$Sueno, na.rm = TRUE), sd(datos2$Sueno, na.rm = TRUE)),
    Media_entrenamiento = c(mean(datos1$Entrenamiento_total, na.rm = TRUE), 
                            mean(datos2$Entrenamiento_total, na.rm = TRUE)),
    SD_entrenamiento = c(sd(datos1$Entrenamiento_total, na.rm = TRUE), 
                         sd(datos2$Entrenamiento_total, na.rm = TRUE)),
    Media_frecuencia = c(mean(datos1$Frecuencia, na.rm = TRUE), 
                         mean(datos2$Frecuencia, na.rm = TRUE)),
    Proporcion_activos = c(mean(datos1$Frecuencia > 0, na.rm = TRUE) * 100,
                           mean(datos2$Frecuencia > 0, na.rm = TRUE) * 100)
  )
}

# Estadísticas comparativas
comparacion <- estadisticas_comparativas(prueba_piloto, muestra_completa, 
                                         "Prueba Piloto (n=30)", "Muestra Completa")
print(comparacion)

# ============================================================
#  PRUEBAS DE HIPÓTESIS COMPARATIVAS
# ============================================================

cat("\n PRUEBAS DE COMPARACIÓN ENTRE MUESTRAS\n")
cat("=======================================\n")

# 3.1 Comparación de medias de sueño
cat("\n COMPARACIÓN DE HORAS DE SUEÑO:\n")
t_test_sueno <- t.test(prueba_piloto$Sueno, muestra_completa$Sueno)
print(t_test_sueno)

# 3.2 Comparación de entrenamiento total
cat("\n COMPARACIÓN DE ENTRENAMIENTO TOTAL:\n")
t_test_entrenamiento <- t.test(prueba_piloto$Entrenamiento_total, 
                               muestra_completa$Entrenamiento_total)
print(t_test_entrenamiento)

# 3.3 Comparación de proporciones (estudiantes activos)
cat("\n COMPARACIÓN DE PROPORCIÓN DE ESTUDIANTES ACTIVOS:\n")
activos_piloto <- sum(prueba_piloto$Frecuencia > 0)
activos_completa <- sum(muestra_completa$Frecuencia > 0)
prop_test <- prop.test(c(activos_piloto, activos_completa), 
                       c(nrow(prueba_piloto), nrow(muestra_completa)))
print(prop_test)

# ============================================================
#  ANÁLISIS DE LA PRUEBA PILOTO (30 OBSERVACIONES)
# ============================================================

cat("\n ANÁLISIS DETALLADO DE LA PRUEBA PILOTO\n")
cat("========================================\n")

# 4.1 Estadísticas descriptivas piloto
cat(" ESTADÍSTICAS DESCRIPTIVAS - PRUEBA PILOTO:\n")
estadisticas_piloto <- prueba_piloto %>%
  summarise(
    n = n(),
    Media_sueno = mean(Sueno, na.rm = TRUE),
    SD_sueno = sd(Sueno, na.rm = TRUE),
    Media_entrenamiento = mean(Entrenamiento_total, na.rm = TRUE),
    SD_entrenamiento = sd(Entrenamiento_total, na.rm = TRUE),
    Proporcion_activos = mean(Frecuencia > 0) * 100,
    Min_entrenamiento = min(Entrenamiento_total, na.rm = TRUE),
    Max_entrenamiento = max(Entrenamiento_total, na.rm = TRUE)
  )
print(estadisticas_piloto)

# 4.2 Distribución por sexo en prueba piloto
cat("\n DISTRIBUCIÓN POR SEXO - PRUEBA PILOTO:\n")
distribucion_sexo_piloto <- prueba_piloto %>%
  group_by(Sexo) %>%
  summarise(
    n = n(),
    Proporcion = n() / nrow(prueba_piloto) * 100,
    Media_sueno = mean(Sueno, na.rm = TRUE),
    Media_entrenamiento = mean(Entrenamiento_total, na.rm = TRUE)
  )
print(distribucion_sexo_piloto)

# 4.3 Distribución por facultad en prueba piloto
cat("\n DISTRIBUCIÓN POR FACULTAD - PRUEBA PILOTO:\n")
distribucion_facultad_piloto <- prueba_piloto %>%
  group_by(Facultad) %>%
  summarise(
    n = n(),
    Proporcion = n() / nrow(prueba_piloto) * 100,
    Media_sueno = mean(Sueno, na.rm = TRUE),
    Media_entrenamiento = mean(Entrenamiento_total, na.rm = TRUE)
  )
print(distribucion_facultad_piloto)






# ============================================================
#  VISUALIZACIONES DE LA PRUEBA PILOTO
# ============================================================

library(ggplot2)
library(dplyr)

cat("\nGENERANDO GRÁFICOS - PRUEBA PILOTO\n")
cat("====================================\n")

# ---------------------------------------------------------------------
# 1. DISTRIBUCIÓN DE HORAS DE SUEÑO POR SEXO
# ---------------------------------------------------------------------

ggplot(prueba_piloto, aes(x = Sexo, y = Sueno, fill = Sexo)) +
  geom_boxplot(alpha = 0.8) +
  labs(
    title = "Distribución de horas de sueño por sexo",
    x = "Sexo",
    y = "Horas de sueño (promedio por noche)"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

  # ---------------------------------------------------------------------
# 2. DISTRIBUCIÓN DE ENTRENAMIENTO TOTAL POR SEXO
# ---------------------------------------------------------------------

ggplot(prueba_piloto, aes(x = Sexo, y = Entrenamiento_total, fill = Sexo)) +
  geom_boxplot(alpha = 0.8) +
  labs(
    title = "Distribución del entrenamiento semanal por sexo",
    x = "Sexo",
    y = "Minutos totales de entrenamiento semanal"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

# ---------------------------------------------------------------------
# 3. DISTRIBUCIÓN DE HORAS DE SUEÑO POR FACULTAD
# ---------------------------------------------------------------------

ggplot(prueba_piloto, aes(x = Facultad, y = Sueno, fill = Facultad)) +
  geom_boxplot(alpha = 0.9) +
  labs(
    title = "Horas de sueño promedio por facultad",
    x = "Facultad",
    y = "Horas de sueño por noche"
  ) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

# ---------------------------------------------------------------------
# 4. DISTRIBUCIÓN DE ENTRENAMIENTO POR FACULTAD
# ---------------------------------------------------------------------

ggplot(prueba_piloto, aes(x = Facultad, y = Entrenamiento_total, fill = Facultad)) +
  geom_boxplot(alpha = 0.9) +
  labs(
    title = "Entrenamiento total semanal por facultad",
    x = "Facultad",
    y = "Minutos de entrenamiento (por semana)"
  ) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

# ---------------------------------------------------------------------
# 5. RELACIÓN ENTRE ENTRENAMIENTO Y SUEÑO
# ---------------------------------------------------------------------

ggplot(prueba_piloto, aes(x = Entrenamiento_total, y = Sueno, color = Sexo)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE, color = "black") +
  labs(
    title = "Relación entre entrenamiento físico y horas de sueño",
    x = "Entrenamiento semanal (minutos totales)",
    y = "Horas promedio de sueño"
  ) +
  theme_minimal(base_size = 13)

# ---------------------------------------------------------------------
# 6. HISTOGRAMAS (distribuciones generales)
# ---------------------------------------------------------------------

ggplot(prueba_piloto, aes(x = Sueno)) +
  geom_histogram(binwidth = 0.5, fill = "#0072B2", color = "white", alpha = 0.8) +
  labs(
    title = "Distribución de las horas de sueño (piloto)",
    x = "Horas promedio por noche",
    y = "Frecuencia"
  ) +
  theme_minimal(base_size = 13)

ggplot(prueba_piloto, aes(x = Entrenamiento_total)) +
  geom_histogram(binwidth = 50, fill = "#009E73", color = "white", alpha = 0.8) +
  labs(
    title = "Distribución del entrenamiento total (piloto)",
    x = "Minutos de entrenamiento semanal",
    y = "Frecuencia"
  ) +
  theme_minimal(base_size = 13)







# ============================================================
#  ANÁLISIS DE LA MUESTRA COMPLETA
# ============================================================

cat("\n📈 ANÁLISIS DETALLADO DE LA MUESTRA COMPLETA\n")
cat("===========================================\n")

# 5.1 Estadísticas descriptivas muestra completa
cat("📊 ESTADÍSTICAS DESCRIPTIVAS - MUESTRA COMPLETA:\n")
estadisticas_completa <- muestra_completa %>%
  summarise(
    n = n(),
    Media_sueno = mean(Sueno, na.rm = TRUE),
    SD_sueno = sd(Sueno, na.rm = TRUE),
    Media_entrenamiento = mean(Entrenamiento_total, na.rm = TRUE),
    SD_entrenamiento = sd(Entrenamiento_total, na.rm = TRUE),
    Proporcion_activos = mean(Frecuencia > 0) * 100,
    Min_entrenamiento = min(Entrenamiento_total, na.rm = TRUE),
    Max_entrenamiento = max(Entrenamiento_total, na.rm = TRUE)
  )
print(estadisticas_completa)

# ============================================================
# 6️⃣ VISUALIZACIONES COMPARATIVAS
# ============================================================

# 6.1 Boxplots comparativos
p1 <- ggplot(datos, aes(x = Tipo_muestra, y = Sueno, fill = Tipo_muestra)) +
  geom_boxplot(alpha = 0.7) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "red") +
  labs(title = "Comparación de Horas de Sueño",
       subtitle = "Prueba Piloto vs Muestra Completa",
       x = "Tipo de Muestra", y = "Horas de sueño") +
  scale_fill_brewer(palette = "Set1") +
  theme(legend.position = "none")

p2 <- ggplot(datos, aes(x = Tipo_muestra, y = Entrenamiento_total, fill = Tipo_muestra)) +
  geom_boxplot(alpha = 0.7) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "red") +
  labs(title = "Comparación de Entrenamiento Total",
       subtitle = "Prueba Piloto vs Muestra Completa",
       x = "Tipo de Muestra", y = "Minutos de entrenamiento semanal") +
  scale_fill_brewer(palette = "Set2") +
  theme(legend.position = "none")

# 6.2 Histogramas comparativos
p3 <- ggplot(datos, aes(x = Sueno, fill = Tipo_muestra)) +
  geom_density(alpha = 0.5) +
  labs(title = "Distribución de Horas de Sueño",
       subtitle = "Comparación entre muestras",
       x = "Horas de sueño", y = "Densidad") +
  scale_fill_brewer(palette = "Set1") +
  facet_wrap(~Tipo_muestra, ncol = 1)

p4 <- ggplot(datos, aes(x = Entrenamiento_total, fill = Tipo_muestra)) +
  geom_density(alpha = 0.5) +
  labs(title = "Distribución de Entrenamiento Total",
       subtitle = "Comparación entre muestras",
       x = "Minutos de entrenamiento semanal", y = "Densidad") +
  scale_fill_brewer(palette = "Set2") +
  facet_wrap(~Tipo_muestra, ncol = 1)

# Mostrar gráficos comparativos
grid.arrange(p1, p2, ncol = 2)
print(p3)
print(p4)

# ============================================================
# 7️⃣ ANÁLISIS INFERENCIAL POR SEPARADO
# ============================================================

# 7.1 Análisis inferencial para prueba piloto
cat("\n🔬 ANÁLISIS INFERENCIAL - PRUEBA PILOTO\n")
cat("=====================================\n")

# Prueba t una muestra - sueño piloto
cat("\n📊 PRUEBA T UNA MUESTRA - SUEÑO (PILOTO):\n")
t_test_piloto_sueno <- t.test(prueba_piloto$Sueno, mu = 7, alternative = "two.sided")
print(t_test_piloto_sueno)

# Correlación piloto
cat("\n📈 CORRELACIÓN ENTRENAMIENTO-SUEÑO (PILOTO):\n")
cor_piloto <- cor.test(prueba_piloto$Entrenamiento_total, prueba_piloto$Sueno, 
                       method = "pearson", use = "complete.obs")
print(cor_piloto)

# 7.2 Análisis inferencial para muestra completa
cat("\n🔬 ANÁLISIS INFERENCIAL - MUESTRA COMPLETA\n")
cat("==========================================\n")

# Prueba t una muestra - sueño completa
cat("\n📊 PRUEBA T UNA MUESTRA - SUEÑO (COMPLETA):\n")
t_test_completa_sueno <- t.test(muestra_completa$Sueno, mu = 7, alternative = "two.sided")
print(t_test_completa_sueno)

# Correlación completa
cat("\n📈 CORRELACIÓN ENTRENAMIENTO-SUEÑO (COMPLETA):\n")
cor_completa <- cor.test(muestra_completa$Entrenamiento_total, muestra_completa$Sueno, 
                         method = "pearson", use = "complete.obs")
print(cor_completa)

# Prueba t dos muestras - sexo (completa)
cat("\n⚖️ PRUEBA T DOS MUESTRAS - SEXO (COMPLETA):\n")
t_test_sexo_completa <- t.test(Sueno ~ Sexo, data = muestra_completa, var.equal = TRUE)
print(t_test_sexo_completa)

# ANOVA por facultad (completa)
cat("\n🎓 ANOVA - FACULTAD (COMPLETA):\n")
anova_completa <- aov(Sueno ~ Facultad, data = muestra_completa)
print(summary(anova_completa))

# ============================================================
# 8️⃣ EVALUACIÓN DE LA REPRESENTATIVIDAD
# ============================================================

cat("\n📏 EVALUACIÓN DE LA REPRESENTATIVIDAD DE LA PRUEBA PILOTO\n")
cat("=======================================================\n")

# 8.1 Comparación de distribuciones por sexo
cat("\n👥 COMPARACIÓN DISTRIBUCIÓN POR SEXO:\n")
sexo_piloto <- table(prueba_piloto$Sexo)
sexo_completa <- table(muestra_completa$Sexo)
distribucion_sexo <- data.frame(
  Sexo = names(sexo_piloto),
  Piloto = as.numeric(sexo_piloto),
  Completa = as.numeric(sexo_completa),
  Proporcion_Piloto = as.numeric(prop.table(sexo_piloto) * 100),
  Proporcion_Completa = as.numeric(prop.table(sexo_completa) * 100)
)
print(distribucion_sexo)

# 8.2 Comparación de distribuciones por facultad
cat("\n🎓 COMPARACIÓN DISTRIBUCIÓN POR FACULTAD:\n")
facultad_piloto <- table(prueba_piloto$Facultad)
facultad_completa <- table(muestra_completa$Facultad)
distribucion_facultad <- data.frame(
  Facultad = names(facultad_piloto),
  Piloto = as.numeric(facultad_piloto),
  Completa = as.numeric(facultad_completa),
  Proporcion_Piloto = as.numeric(prop.table(facultad_piloto) * 100),
  Proporcion_Completa = as.numeric(prop.table(facultad_completa) * 100)
)
print(distribucion_facultad)

# Test chi-cuadrado para homogeneidad de distribuciones
cat("\n📊 TEST CHI-CUADRADO PARA HOMOGENEIDAD:\n")
chi_test_sexo <- chisq.test(rbind(sexo_piloto, sexo_completa))
print(chi_test_sexo)

# ============================================================
# 9️⃣ RESUMEN EJECUTIVO COMPARATIVO
# ============================================================

cat("\n📋 RESUMEN EJECUTIVO COMPARATIVO\n")
cat("===============================\n")

cat("🔹 TAMAÑOS DE MUESTRA:\n")
cat("   • Prueba piloto:", nrow(prueba_piloto), "estudiantes\n")
cat("   • Muestra completa:", nrow(muestra_completa), "estudiantes\n")

cat("\n🔹 HORAS DE SUEÑO:\n")
cat("   • Piloto:", round(mean(prueba_piloto$Sueno, na.rm = TRUE), 2), "horas (SD:", round(sd(prueba_piloto$Sueno, na.rm = TRUE), 2), ")\n")
cat("   • Completa:", round(mean(muestra_completa$Sueno, na.rm = TRUE), 2), "horas (SD:", round(sd(muestra_completa$Sueno, na.rm = TRUE), 2), ")\n")
cat("   • Diferencia significativa:", ifelse(t_test_sueno$p.value < 0.05, "SÍ", "NO"), "(p =", round(t_test_sueno$p.value, 4), ")\n")

cat("\n🔹 ENTRENAMIENTO SEMANAL:\n")
cat("   • Piloto:", round(mean(prueba_piloto$Entrenamiento_total, na.rm = TRUE), 2), "minutos\n")
cat("   • Completa:", round(mean(muestra_completa$Entrenamiento_total, na.rm = TRUE), 2), "minutos\n")
cat("   • Diferencia significativa:", ifelse(t_test_entrenamiento$p.value < 0.05, "SÍ", "NO"), "(p =", round(t_test_entrenamiento$p.value, 4), ")\n")

cat("\n🔹 CORRELACIÓN ENTRENAMIENTO-SUEÑO:\n")
cat("   • Piloto: r =", round(cor_piloto$estimate, 3), "(p =", round(cor_piloto$p.value, 4), ")\n")
cat("   • Completa: r =", round(cor_completa$estimate, 3), "(p =", round(cor_completa$p.value, 4), ")\n")

cat("\n🔹 PROPORCIÓN DE ESTUDIANTES ACTIVOS:\n")
cat("   • Piloto:", round(mean(prueba_piloto$Frecuencia > 0) * 100, 1), "%\n")
cat("   • Completa:", round(mean(muestra_completa$Frecuencia > 0) * 100, 1), "%\n")
cat("   • Diferencia significativa:", ifelse(prop_test$p.value < 0.05, "SÍ", "NO"), "(p =", round(prop_test$p.value, 4), ")\n")

cat("\n🔹 REPRESENTATIVIDAD DE LA PRUEBA PILOTO:\n")
cat("   • Distribución por sexo similar:", ifelse(chi_test_sexo$p.value > 0.05, "SÍ", "NO"), "(p =", round(chi_test_sexo$p.value, 4), ")\n")

# ============================================================
# 🔟 EXPORTACIÓN DE RESULTADOS COMPARATIVOS
# ============================================================

# Guardar datos con identificación de muestra
write_csv(datos, "datos_con_tipo_muestra.csv")

# Guardar resultados comparativos
resultados_comparativos <- list(
  Estadisticas_comparativas = comparacion,
  Pruebas_t = list(
    Sueno = t_test_sueno,
    Entrenamiento = t_test_entrenamiento
  ),
  Proporciones = prop_test,
  Correlaciones = list(
    Piloto = cor_piloto,
    Completa = cor_completa
  ),
  Representatividad = chi_test_sexo
)

saveRDS(resultados_comparativos, "resultados_comparativos_piloto_vs_completa.rds")

cat("\n✅ ANÁLISIS COMPARATIVO COMPLETADO EXITOSAMENTE\n")
cat("📁 Archivos guardados:\n")
cat("   - datos_con_tipo_muestra.csv\n")
cat("   - resultados_comparativos_piloto_vs_completa.rds\n")

# ============================================================
# FIN DEL SCRIPT MEJORADO CON COMPARACIÓN PILOTO vs COMPLETA
# ============================================================

# ============================================================
#  ANÁLISIS ANOVA COMPLETO
# ============================================================

cat("\n🎓 ANÁLISIS DE VARIANZA (ANOVA)\n")
cat("===============================\n")

# 1. ANOVA por Facultad
cat("\n📊 ANOVA - HORAS DE SUEÑO POR FACULTAD:\n")
anova_facultad <- aov(Sueno ~ Facultad, data = muestra_completa)
print(summary(anova_facultad))

# 2. ANOVA por Sexo
cat("\n⚖️ ANOVA - HORAS DE SUEÑO POR SEXO:\n")
anova_sexo <- aov(Sueno ~ Sexo, data = muestra_completa)
print(summary(anova_sexo))

# 3. ANOVA de dos vías (Facultad * Sexo)
cat("\n🔀 ANOVA DE DOS VÍAS - FACULTAD * SEXO:\n")
anova_dos_vias <- aov(Sueno ~ Facultad * Sexo, data = muestra_completa)
print(summary(anova_dos_vias))

# 4. Verificación de supuestos del ANOVA
cat("\n📋 VERIFICACIÓN DE SUPUESTOS DEL ANOVA:\n")

# Normalidad de residuos
cat("PRUEBA DE NORMALIDAD - SHAPIRO-WILK:\n")
shapiro_anova <- shapiro.test(residuals(anova_facultad))
print(shapiro_anova)

# Homogeneidad de varianzas
cat("PRUEBA DE HOMOGENEIDAD - LEVENE:\n")
levene_anova <- leveneTest(Sueno ~ Facultad, data = muestra_completa)
print(levene_anova)

# 5. Prueba post-hoc si ANOVA es significativo
if(summary(anova_facultad)[[1]]$"Pr(>F)"[1] < 0.05) {
  cat("\n🔍 PRUEBA POST-HOC - TUKEY HSD:\n")
  tukey_facultad <- TukeyHSD(anova_facultad)
  print(tukey_facultad)
  
  # Visualización de diferencias
  plot(tukey_facultad, las = 1, col = "lightblue")
  title("Comparaciones Múltiples - Facultades")
}

