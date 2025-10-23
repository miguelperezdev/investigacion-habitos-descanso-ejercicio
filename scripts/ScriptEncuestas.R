# ============================================================
# 🔹 Análisis de encuesta - Inferencia Estadística (Icesi)
# Prueba Piloto + Muestra Final
# Autor: Miguel Pérez Ojeda
# ============================================================

# 🧩 Librerías necesarias
library(readr)
library(dplyr)
library(ggplot2)
library(car)
library(agricolae)
library(rstatix)
library(nortest)

# ============================================================
# 1️⃣ Importación de datos
# ============================================================

datos <- read_csv("data/Encuesta - Inferencia Estadística.csv")

# Renombrar columnas para trabajar más fácil
colnames(datos) <- c("Fecha", "Facultad", "Sexo", "Frecuencia", "Duracion", "Sueno")

# Convertir a tipo numérico las variables correspondientes
datos <- datos %>%
  mutate(
    Frecuencia = as.numeric(Frecuencia),
    Duracion = as.numeric(Duracion),
    Sueno = as.numeric(Sueno)
  )

# Crear variable derivada: minutos de entrenamiento semanal
datos <- datos %>%
  mutate(Entrenamiento_total = Frecuencia * Duracion)

# ============================================================
# 2️⃣ Verificación inicial
# ============================================================

summary(datos)
str(datos)

# Valores "raros" o posibles errores
datos %>%
  filter(
    Frecuencia > 14 | Duracion > 600 | Sueno > 14 | Frecuencia < 0 | Duracion < 0 | Sueno < 0
  )

# ============================================================
# 3️⃣ Estadística descriptiva
# ============================================================

# Promedios generales
datos %>%
  summarise(
    Promedio_entrenamiento = mean(Entrenamiento_total, na.rm = TRUE),
    Promedio_sueno = mean(Sueno, na.rm = TRUE)
  )

# Promedio de horas de sueño y entrenamiento por sexo
datos %>%
  group_by(Sexo) %>%
  summarise(
    Promedio_sueno = mean(Sueno, na.rm = TRUE),
    Promedio_entrenamiento = mean(Entrenamiento_total, na.rm = TRUE)
  )

# ============================================================
# 4️⃣ Visualización general
# ============================================================

# Boxplots
ggplot(datos, aes(x = Sexo, y = Sueno, fill = Sexo)) +
  geom_boxplot() +
  labs(title = "Horas de sueño por sexo", y = "Horas de sueño", x = "Sexo")

ggplot(datos, aes(x = Facultad, y = Sueno, fill = Facultad)) +
  geom_boxplot() +
  labs(title = "Horas de sueño por facultad", y = "Horas de sueño", x = "Facultad") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Dispersión: entrenamiento vs sueño
ggplot(datos, aes(x = Entrenamiento_total, y = Sueno)) +
  geom_point(color = "darkgreen") +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(title = "Relación entre entrenamiento y horas de sueño")

# ============================================================
# 5️⃣ Pruebas inferenciales
# ============================================================

# 💤 Prueba t de una muestra (¿duermen menos de 7h/día?)
t.test(datos$Sueno, mu = 7, alternative = "less")

# ⚖️ Prueba t de dos muestras (hombres vs mujeres)
t.test(Sueno ~ Sexo, data = datos)

# 📊 ANOVA - comparación entre facultades
anova_model <- aov(Sueno ~ Facultad, data = datos)
summary(anova_model)

# Verificación de supuestos
shapiro.test(residuals(anova_model)) # Normalidad
leveneTest(Sueno ~ Facultad, data = datos) # Homogeneidad de varianzas

# Si las varianzas son homogéneas:
LSD.test(anova_model, "Facultad", console = TRUE)

# Si no son homogéneas:
games_howell_test(datos, Sueno ~ Facultad)

# 🔁 Correlación entre entrenamiento y sueño
cor.test(datos$Entrenamiento_total, datos$Sueno, method = "pearson")

# 📈 Regresión lineal
modelo <- lm(Sueno ~ Entrenamiento_total, data = datos)
summary(modelo)
plot(modelo)

# ============================================================
# 6️⃣ Cosas interesantes (exploración)
# ============================================================

# Relación entre duración y frecuencia del entrenamiento
ggplot(datos, aes(x = Frecuencia, y = Duracion)) +
  geom_jitter(color = "purple", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black") +
  labs(title = "Relación entre frecuencia y duración del entrenamiento")

# Distribución de horas de sueño
ggplot(datos, aes(x = Sueno)) +
  geom_histogram(binwidth = 0.5, fill = "skyblue", color = "white") +
  labs(title = "Distribución de horas de sueño")

# ============================================================
# 7️⃣ Exportar resultados limpios
# ============================================================

write_csv(datos, "datos_limpios.csv")

# ============================================================
# FIN DEL SCRIPT
# ============================================================
