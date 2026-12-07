# ANALISIS MULTIVARIADO: COSTOS MEDICOS
install.packages(c("tidyverse", "car", "lmtest"))
library(tidyverse)
library(car)
library(lmtest)

url <- "https://raw.githubusercontent.com/krish1407/Medical-Cost-Personal-Datasets/master/insurance.csv"
download.file(url, "insurance.csv", mode = "wb")
datos <- read.csv("insurance.csv", stringsAsFactors = FALSE)

dim(datos)
str(datos)
summary(datos)
colSums(is.na(datos))
sum(duplicated(datos))

datos <- datos |> distinct() |> drop_na()
datos$sex <- factor(datos$sex)
datos$smoker <- factor(datos$smoker)
datos$region <- factor(datos$region)

# Descriptivos
summary(datos)
sapply(datos[c("age", "bmi", "children", "charges")], sd)
table(datos$sex)
table(datos$smoker)
table(datos$region)

# Graficos
ggplot(datos, aes(charges)) +
  geom_histogram(bins = 30, color = "white") +
  labs(title = "Distribucion de costos medicos",
       x = "Costos medicos (USD)", y = "Frecuencia")

ggplot(datos, aes(smoker, charges)) +
  geom_boxplot() +
  labs(title = "Costos medicos segun tabaquismo",
       x = "Tabaquismo", y = "Costos medicos (USD)")

ggplot(datos, aes(age, charges)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Edad y costos medicos",
       x = "Edad", y = "Costos medicos (USD)")

# Regresion lineal multiple
modelo <- lm(charges ~ age + sex + bmi + children + smoker + region,
             data = datos)
summary(modelo)

# Diagnostico y supuestos
par(mfrow = c(2, 2))
plot(modelo)
par(mfrow = c(1, 1))
vif(modelo)
bptest(modelo)
qqnorm(residuals(modelo))
qqline(residuals(modelo))

# Exportar tabla de coeficientes
write.csv(as.data.frame(summary(modelo)$coefficients),
          "tabla_coeficientes_modelo.csv")
