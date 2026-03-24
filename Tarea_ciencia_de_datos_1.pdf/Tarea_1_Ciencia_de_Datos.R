library(haven)
library(dplyr)

library(haven)
library(dplyr)
library(ggplot2)
library(broom)
# install.packages('sandwich')
library(sandwich)
# install.packages('lmtest')
library(lmtest)
# install.packages('stargazer')
library(stargazer)
library(plm)
library(tibble)
library(tidyverse)
data <- read_dta("C:/Users/junwe/Downloads/202408091215A665F0C336D2A52B__casestudy_dropout.dta")
print(data)

setwd("C:/Users/junwe/Downloads/Tarea1CienciaDatos")

#Pregunta 1

nrow(data)

#La muestra tiene 8516 fila y 19 columnas. IDstudent es el identificador único del estudiante 
#e IDschool es el establecimiento en el que el estudiante estaba vinculado antes de desertar.
#La unidad de analisis es de estudiantes, pues cada fila representa un estudiante.

#Pregunta 2 

# Crear una función para calcular estadísticas descriptivas

vars <- data[, c("Age", "Female", "AttendanceIn2021", "GPAin2021", "MunicipalSchool")]

descriptive_stats <- function(x) {
  c(
    N = sum(!is.na(x)),
    Mean = mean(x, na.rm = TRUE),
    Median = median(x, na.rm = TRUE),
    SD = sd(x, na.rm = TRUE),
    P25 = quantile(x, 0.25, na.rm = TRUE),
    P75 = quantile(x, 0.75, na.rm = TRUE)
  )
}

# Aplicar la función a cada variable
descriptive_table <- sapply(vars, descriptive_stats)

# Transponer la tabla para que sea más fácil de leer
descriptive_table <- t(descriptive_table)

# Mostrar la tabla
print(descriptive_table)
write.csv(descriptive_table, file = "descriptive_tablepregnta2.csv", row.names = TRUE)

#Pregunta 3

datachileno <- data %>%
  filter(Migrant == 0)

vars <- datachileno[, c("Age", "Female", "AttendanceIn2021", "GPAin2021", "MunicipalSchool")]

descriptive_stats <- function(x) {
  c(
    N = sum(!is.na(x)),
    Mean = mean(x, na.rm = TRUE),
    Median = median(x, na.rm = TRUE),
    SD = sd(x, na.rm = TRUE),
    P25 = quantile(x, 0.25, na.rm = TRUE),
    P75 = quantile(x, 0.75, na.rm = TRUE)
  )
}

# Aplicar la función a cada variable
descriptive_tablechileno <- sapply(vars, descriptive_stats)

# Transponer la tabla para que sea más fácil de leer
descriptive_tablechileno <- t(descriptive_tablechileno)

dataextranjero <- data %>%
  filter(Migrant == 1)

vars <- dataextranjero[, c("Age", "Female", "AttendanceIn2021", "GPAin2021", "MunicipalSchool")]

descriptive_stats <- function(x) {
  c(
    N = sum(!is.na(x)),
    Mean = mean(x, na.rm = TRUE),
    Median = median(x, na.rm = TRUE),
    SD = sd(x, na.rm = TRUE),
    P25 = quantile(x, 0.25, na.rm = TRUE),
    P75 = quantile(x, 0.75, na.rm = TRUE)
  )
}

# Aplicar la función a cada variable
descriptive_tableextranjero <- sapply(vars, descriptive_stats)

# Transponer la tabla para que sea más fácil de leer
descriptive_tableextranjero <- t(descriptive_tableextranjero)

print(descriptive_tablechileno)
print(descriptive_tableextranjero)

write.csv(descriptive_tablechileno, file = "descriptive_tablechilenopregunta3.csv", row.names = TRUE)
write.csv(descriptive_tableextranjero, file = "descriptive_tableextranjeripregunta3.csv", row.names = TRUE)

#existen pequeñas diferencias, en edad los chilenos son mayores, los extrajeros atienden 
#más a establecimientos municipales y tambien tienen mejor promedio.

#pregunta 4

# Test de medias para Age
t_age <- t.test(Age ~ Migrant, data = data, var.equal = FALSE)

# Test de medias para AttendanceIn2021
t_attendance <- t.test(AttendanceIn2021 ~ Migrant, data = data, var.equal = FALSE)

# Test de medias para GPAin2021
t_gpa <- t.test(GPAin2021 ~ Migrant, data = data, var.equal = FALSE)

t_age
t_attendance
t_gpa


#La edad y las notas no tienen diferencias significativas pero si existen diferencias 
#en la asistencia

# Test de medias para Female
t_female <- t.test(Female ~ Migrant, data = data, var.equal = FALSE)

# Test de medias para MunicipalSchool
t_municipal <- t.test(MunicipalSchool ~ Migrant, data = data, var.equal = FALSE)

t_female
t_municipal

# Combinar todos los resultados en una tabla

summarize_ttest <- function(t_test_result) {
  data.frame(
    `Media Grupo 0` = t_test_result$estimate[1],
    `Media Grupo 1` = t_test_result$estimate[2],
    `Diferencia de Medias` = diff(t_test_result$estimate),
    `Valor p` = t_test_result$p.value
  )
}

# Resumir los resultados de cada t-test
results_age <- summarize_ttest(t_age)
results_attendance <- summarize_ttest(t_attendance)
results_gpa <- summarize_ttest(t_gpa)
results_female <- summarize_ttest(t_female)
results_municipal <- summarize_ttest(t_municipal)
all_results <- rbind(
  Age = results_age,
  AttendanceIn2021 = results_attendance,
  GPAin2021 = results_gpa,
  Female = results_female,
  MunicipalSchool = results_municipal
)

# Mostrar la tabla de resultados
print(all_results)
#Existen diferencias significativas en el genero pero no en los establecimientos eduacionales
#En comparacion a la pregunta 3

#pregunta 5 

databasica <- data %>%
  filter(SchoolGrade2022  <= 8)

# Test de medias para Age
t_age <- t.test(Age ~ Migrant, data = databasica, var.equal = FALSE)

# Test de medias para AttendanceIn2021
t_attendance <- t.test(AttendanceIn2021 ~ Migrant, data = databasica, var.equal = FALSE)

# Test de medias para GPAin2021
t_gpa <- t.test(GPAin2021 ~ Migrant, data = databasica, var.equal = FALSE)

t_age
t_attendance
t_gpa


#La edad  no tiene diferencia significativa pero si existen diferencias 
#en la asistencia y en las notas

# Test de medias para Female
t_female <- t.test(Female ~ Migrant, data = databasica, var.equal = FALSE)

# Test de medias para MunicipalSchool
t_municipal <- t.test(MunicipalSchool ~ Migrant, data = databasica, var.equal = FALSE)

t_female
t_municipal
results <- tibble(
  Variable = c("Edad", "Asistencia en 2021", "GPA en 2021", "Género (Female)", "Tipo de Escuela (Municipal)"),
  `Grupo 0 (Chilenos)` = c(mean(databasica$Age[databasica$Migrant == 0]), 
                           mean(databasica$AttendanceIn2021[databasica$Migrant == 0]), 
                           mean(databasica$GPAin2021[databasica$Migrant == 0]), 
                           mean(databasica$Female[databasica$Migrant == 0]), 
                           mean(databasica$MunicipalSchool[databasica$Migrant == 0])),
  `Grupo 1 (Migrantes)` = c(mean(databasica$Age[databasica$Migrant == 1]), 
                            mean(databasica$AttendanceIn2021[databasica$Migrant == 1]), 
                            mean(databasica$GPAin2021[databasica$Migrant == 1]), 
                            mean(databasica$Female[databasica$Migrant == 1]), 
                            mean(databasica$MunicipalSchool[databasica$Migrant == 1])),
  `Diferencia de Medias` = c(t_age$estimate[1] - t_age$estimate[2], 
                             t_attendance$estimate[1] - t_attendance$estimate[2], 
                             t_gpa$estimate[1] - t_gpa$estimate[2], 
                             t_female$estimate[1] - t_female$estimate[2], 
                             t_municipal$estimate[1] - t_municipal$estimate[2]),
  `Valor p` = c(t_age$p.value, 
                t_attendance$p.value, 
                t_gpa$p.value, 
                t_female$p.value, 
                t_municipal$p.value),
  Significativa = c(ifelse(t_age$p.value < 0.05, "Sí", "No"), 
                    ifelse(t_attendance$p.value < 0.05, "Sí", "No"), 
                    ifelse(t_gpa$p.value < 0.05, "Sí", "No"), 
                    ifelse(t_female$p.value < 0.05, "Sí", "No"), 
                    ifelse(t_municipal$p.value < 0.05, "Sí", "No"))
)

# Imprimir tabla con los resultados
print(results)

#eisten diferencias significativas en el genero pero no en el tipo de establecimiento 

#pregunta 6 

# Instalar y cargar las librerías necesarias
library(ggplot2)

# Convertir DropoutDate a tipo Date si no lo está
data$DropoutDate <- as.Date(data$DropoutDate)

# Crear el histograma
ggplot(data, aes(x = DropoutDate)) +
  geom_histogram(binwidth = 1, fill = "blue", color = "black") +
  geom_vline(aes(xintercept = as.Date("2022-05-30")), color = "red", linetype = "dashed", size = 1) +
  labs(title = "Distribución de la Fecha de Desvinculación",
       x = "Fecha de Desvinculación",
       y = "Frecuencia") +
  theme_minimal()

ggplot(data, aes(x = as.factor(DayOfWeekDroppedOut))) +
  geom_bar(fill = "blue", color = "black") +
  labs(title = "Frecuencia de Desvinculación por Día de la Semana",
       x = "Día de la Semana",
       y = "Frecuencia") +
  scale_x_discrete(labels = c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")) +
  theme_minimal()

#pregunta 7 

library(dplyr)
library(ggplot2)

# Convertir DropoutDate a tipo Date si no lo está
data$DropoutDate <- as.Date(data$DropoutDate)

# Colapsar por fecha y calcular la fracción de alumnos listados en el reporte
summary_data <- data %>%
  group_by(DropoutDate) %>%
  summarise(
    total = n(),
    listed_in_report = sum(ListedInDropoutReport, na.rm = TRUE),
    fraction_listed = listed_in_report / total
  )

ggplot(summary_data, aes(x = DropoutDate, y = fraction_listed)) +
  geom_point(color = "blue") +
  geom_vline(aes(xintercept = as.Date("2022-05-30")), color = "red", linetype = "dashed", size = 1) +
  labs(title = "Fracción de Alumnos Listados en el Reporte por Fecha de Desvinculación",
       x = "Fecha de Desvinculación",
       y = "Fracción Listados en Reporte") +
  theme_minimal()

#pregunta 8
#pregunta 9
#pregunta 10
#pregunta 11
#pregunta 12


library(lmtest)
library(sandwich)

# Suponiendo que los datos están en un data frame llamado `data`
# La variable Ti (tratamiento) es ListedInDropoutReport y la variable yi es EnrolledByAug312022

# Modelo de regresión lineal
modelo <- lm(EnrolledByAug312022 ~ ListedInDropoutReport, data = data)

# Errores estándar robustos clusterizados a nivel de colegio
# Usamos la variable IDSchool para agrupar
coefs_cluster <- coeftest(modelo, vcov = vcovCL, cluster = ~IDschool)

# Mostrar resultados de la regresión
summary(coefs_cluster)

# Alternativamente, puedes mostrar los resultados en una tabla más limpia usando stargazer si lo tienes instalado:
library(stargazer)
stargazer(coefs_cluster, type = "text")

# Comparar con un test t de medias
t_test <- t.test(EnrolledByAug312022 ~ ListedInDropoutReport, data = data)
t_test

#el test de medias arroja el mismo coeficiente que la regresion 0.865 para listedindropoutreport = 0

#pregunta 13
library(broom)
bd_panel <- pdata.frame(data, index = "IDschool")

# (a) Modelo de regresión con efectos fijos a nivel de colegio
model_fixed_effects <- plm(EnrolledByAug312022 ~ ListedInDropoutReport,
                           data = bd_panel,
                           model = "within")

# Ajustar errores estándar clusterizados a nivel de colegio
clustered_se_fixed <- coeftest(model_fixed_effects, vcov = vcovHC(model_fixed_effects, cluster = "group"))

# Crear una tabla con los resultados de efectos fijos
results_fixed_effects <- tidy(clustered_se_fixed)

# (b) Modelo de regresión con efectos fijos y variables de control
model_with_controls <- plm(EnrolledByAug312022 ~ ListedInDropoutReport + Migrant + Female + Age + PrioritaryStudentIn2021 + GPAin2021,
                           data = bd_panel,
                           model = "within")

# Ajustar errores estándar clusterizados a nivel de colegio
clustered_se_controls <- coeftest(model_with_controls, vcov = vcovHC(model_with_controls, cluster = "group"))

# Crear una tabla con los resultados de efectos fijos y controles
results_with_controls <- tidy(clustered_se_controls)

# Mostrar los resultados en una tabla combinada
stargazer(
  model_fixed_effects,
  model_with_controls,
  type = "text",
  title = "Resultados de Regresiones con Efectos Fijos y Controles",
  column.labels = c("Efectos Fijos", "Efectos Fijos con Controles"),
  covariate.labels = c("Listado en Reporte", "Migrant", "Female", "Age", "PrioritaryStudentIn2021", "GPAin2021"),
  omit.stat = c("f", "ser"),
  digits = 3
)

bd_filtered <- subset(data, format(as.Date(DropoutDate), "%m") %in% c("05", "06"))

# Convertir los datos filtrados a un formato panel para incluir efectos fijos
bd_panel_filtered <- pdata.frame(bd_filtered, index = "IDschool")

# (c) Modelo de regresión con efectos fijos a nivel de colegio en la muestra restringida
model_fixed_effects_filtered <- plm(EnrolledByAug312022 ~ ListedInDropoutReport,
                                    data = bd_panel_filtered,
                                    model = "within")

# Ajustar errores estándar clusterizados a nivel de colegio
clustered_se_fixed_filtered <- coeftest(model_fixed_effects_filtered, vcov = vcovHC(model_fixed_effects_filtered, cluster = "group"))

# Crear una tabla con los resultados de efectos fijos en la muestra restringida
results_fixed_effects_filtered <- tidy(clustered_se_fixed_filtered)

# (d) Modelo de regresión con efectos fijos y variables de control en la muestra restringida
model_with_controls_filtered <- plm(EnrolledByAug312022 ~ ListedInDropoutReport + Migrant + Female + Age + PrioritaryStudentIn2021 + GPAin2021,
                                    data = bd_panel_filtered,
                                    model = "within")

# Ajustar errores estándar clusterizados a nivel de colegio
clustered_se_controls_filtered <- coeftest(model_with_controls_filtered, vcov = vcovHC(model_with_controls_filtered, cluster = "group"))

# Crear una tabla con los resultados de efectos fijos y controles en la muestra restringida
results_with_controls_filtered <- tidy(clustered_se_controls_filtered)

# Mostrar los resultados en una tabla combinada
stargazer(
  model_fixed_effects_filtered,
  model_with_controls_filtered,
  type = "text",
  title = "Resultados de Regresiones con Efectos Fijos y Controles en la Muestra Restringida",
  column.labels = c("Efectos Fijos (Mayo/Junio)", "Efectos Fijos con Controles (Mayo/Junio)"),
  covariate.labels = c("Listado en Reporte", "Migrant", "Female", "Age", "PrioritaryStudentIn2021", "GPAin2021"),
  omit.stat = c("f", "ser"),
  digits = 3
)

#pregunta 15

# Realizar el test de medias para las variables especificadas
Migrant_test = t.test(Migrant ~ DroppedOutMay30Before, data = data, var.equal = FALSE)
Female_test = t.test(Female ~ DroppedOutMay30Before, data = data, var.equal = FALSE)
Age_test = t.test(Age ~ DroppedOutMay30Before, data = data, var.equal = FALSE)
PrioritaryStudentIn2021_test = t.test(PrioritaryStudentIn2021 ~ DroppedOutMay30Before, data = data, var.equal = FALSE)
GPAin2021_test = t.test(GPAin2021 ~ DroppedOutMay30Before, data = data, var.equal = FALSE)

results_df <- bind_rows(
  tidy(Migrant_test) %>% mutate(Variable = "Migrant"),
  tidy(Female_test) %>% mutate(Variable = "Female"),
  tidy(Age_test) %>% mutate(Variable = "Age"),
  tidy(PrioritaryStudentIn2021_test) %>% mutate(Variable = "PrioritaryStudentIn2021"),
  tidy(GPAin2021_test) %>% mutate(Variable = "GPAin2021")
)

# Seleccionamos y renombramos las columnas de interés
results_df <- results_df %>%
  select(Variable, estimate, statistic, p.value, conf.low, conf.high) %>%
  rename(
    `Variable` = Variable,
    `Mean Difference` = estimate,
    `t Value` = statistic,
    `p Value` = p.value,
    `95% CI Lower` = conf.low,
    `95% CI Upper` = conf.high
  )

# Mostramos la tabla
print(results_df)

#pregunta 16
library(fixest)

model1 <- feols(EnrolledByAug312022 ~ DroppedOutMay30Before, data = data)


model2 <- feols(EnrolledByAug312022 ~ DroppedOutMay30Before | IDschool, data = data)

model3 <- feols(EnrolledByAug312022 ~ DroppedOutMay30Before + Migrant + Female + Age + PrioritaryStudentIn2021 + GPAin2021 | IDschool, data = data)


etable(list(model1, model2, model3), tex=FALSE) 


#pregunta 18
modelo <- lm(EnrolledByAug312022 ~ DroppedOutMay30Before, data = data)

modelo_hombres <- lm(EnrolledByAug312022 ~ DroppedOutMay30Before, data = subset(data, Female == 0))

modelo_mujeres <- lm(EnrolledByAug312022 ~ DroppedOutMay30Before, data = subset(data, Female == 1))

# Obtener errores estándar robustos clusterizados por IDSchool
clustered_se_mujeres <- coeftest(modelo_mujeres, vcov = vcovCL(modelo_mujeres, cluster = ~ IDschool))
clustered_se_hombres <- coeftest(modelo_hombres, vcov = vcovCL(modelo_hombres, cluster = ~ IDschool))

# Mostrar resultados en una tabla
stargazer(modelo,clustered_se_hombres, clustered_se_mujeres, type = "text", 
          column.labels = c("Todos", "Hombres","Mujeres"),
          dep.var.labels = "EnrolledByAug312022", 
          covariate.labels = c("DroppedOutMay30Before", "Constant"),
          digits = 3)

#pregunta 19

modelo_extendido <- lm(EnrolledByAug312022 ~ DroppedOutMay30Before * Female, data = data)

# Obtener errores estándar robustos clusterizados por IDSchool
res_modelo_extendido <- cluster_se(modelo_extendido, "IDschool")

# Mostrar resultados
stargazer(res_modelo_extendido, type = "text",
          dep.var.labels = "EnrolledByAug312022",
          covariate.labels = c("Intercept", "DroppedOutMay30Before", "Female", "DroppedOutMay30Before x Female"),
          digits = 3)

#prgunta 20

model_1 <- lm(GraduatedIn2022 ~ DroppedOutMay30Before, data = data)


model_2 <- lm(GraduatedIn2022 ~ DroppedOutMay30Before + EnrolledByAug312022, data = data)

stargazer(model_1, model_2, type = "text",
          title = "Regresiones de Graduación en 2022",
          covariate.labels = c("Desvinculado Antes del 30 de Mayo", "Matriculado al 31 de Agosto"),
          dep.var.labels = "Graduado en 2022",
          align = TRUE)

#pregunta 21

# Suponiendo que tienes un dataframe llamado 'data' que contiene las variables 'GraduatedIn2022' y 'DroppedOutMay30Before'

# Correr la regresión inicial
modelo_inicial <- lm(EnrolledByAug312022 ~ DroppedOutMay30Before, data = data)

# Obtener el coeficiente de la variable 'DroppedOutMay30Before' (que es gamma_1)
gamma_original <- coef(modelo_inicial)["DroppedOutMay30Before"]

# Imprimir el valor de gamma_original
gamma_original

set.seed(444) # Fijar semilla para reproducibilidad
n <- nrow(data) # Número de observaciones

# Crear una matriz de 1000 columnas con valores aleatorios de 0 y 1
D_random <- replicate(1000, sample(0:1, n, replace = TRUE))

gamma_k <- numeric(1000) # Vector para almacenar los coeficientes

for (k in 1:1000) {
  # Correr la regresión con la variable rerandomizada D_k
  modelo_k <- lm(GraduatedIn2022 ~ D_random[, k], data = data)
  
  # Guardar el coeficiente de D_k
  gamma_k[k] <- coef(modelo_k)[2] # El coeficiente está en la segunda posición
}

# Calcular los percentiles 2.5 y 97.5
percentil_2_5 <- quantile(gamma_k, 0.025)
percentil_97_5 <- quantile(gamma_k, 0.975)

# Crear el histograma
hist(gamma_k, breaks = 30, main = "Distribución de gamma_k", xlab = "gamma_k", col = "lightblue")

# Añadir las barras verticales
abline(v = percentil_2_5, col = "red", lwd = 2, lty = 2)
abline(v = percentil_97_5, col = "red", lwd = 2, lty = 2)
abline(v = gamma_original, col = "blue", lwd = 2)

# Calcular el percentil de gamma_original en la distribución de gamma_k
percentil_gamma_original <- ecdf(gamma_k)(gamma_original)
percentil_gamma_original