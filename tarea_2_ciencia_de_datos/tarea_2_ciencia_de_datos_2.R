library(haven)
library(dplyr)
#install.packages('haven')
library(haven)
library(dplyr)
library(ggplot2)

install.packages('stargazer')
library(stargazer)
library(tibble)
install.packages('tidyverse')
library(tidyverse)

install.packages("rdrobust")
library(rdrobust)

data <- read_dta("C:/Users/Junwei/Downloads/202408091215A665F0C336D2A52B__casestudy_dropout.dta")


setwd("C:/Users/Junwei/Downloads/Tarea1CienciaDatos")



# Cargar las librerías necesarias
library(ggplot2)
library(dplyr)
library(rdrobust)



# Cargar las librerías necesarias
library(ggplot2)
library(dplyr)

# Crear los datos aleatorios (a partir del ejemplo)
set.seed(123)
data1 <- data.frame(
  SchoolDaysFromMay302022 = rnorm(500, mean = 0, sd = 15),  # Simulación de la variable de ejecución
  Outcome = rnorm(500, mean = 0, sd = 5)  # Variable dependiente para el ajuste de regresión
)


# Crear el gráfico de frecuencias con la línea del cutoff
ggplot(data1, aes(x = SchoolDaysFromMay302022)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black", alpha = 0.7) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red", size = 1) +
  labs(title = "Frecuencia de SchoolDaysFromMay302022", 
       x = "Días Escolares desde el 30 de Mayo de 2022", 
       y = "Frecuencia") +
  theme_minimal()


data1 <- data1 %>%
  mutate(right_of_cutoff = ifelse(SchoolDaysFromMay302022 >= 0, 1, 0))

# Ajustar las regresiones a cada lado del cutoff
left_regression <- lm(Outcome ~ SchoolDaysFromMay302022, data = data1 %>% filter(SchoolDaysFromMay302022 < 0))
right_regression <- lm(Outcome ~ SchoolDaysFromMay302022, data = data1 %>% filter(SchoolDaysFromMay302022 >= 0))

# Predecir los valores para cada lado del cutoff
data1 <- data1 %>%
  mutate(
    pred_left = ifelse(SchoolDaysFromMay302022 < 0, predict(left_regression, newdata = data1), NA),
    pred_right = ifelse(SchoolDaysFromMay302022 >= 0, predict(right_regression, newdata = data1), NA)
  )

# Graficar los puntos y las regresiones, permitiendo discontinuidad en el cutoff
ggplot(data1, aes(x = SchoolDaysFromMay302022, y = Outcome)) +
  geom_point(alpha = 0.4) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red", size = 1) +
  geom_line(aes(y = pred_left), color = "blue", linetype = "solid", size = 1.2) +  # Proyección lineal a la izquierda del cutoff
  geom_line(aes(y = pred_right), color = "green", linetype = "solid", size = 1.2) +  # Proyección lineal a la derecha del cutoff
  labs(title = "Regresión Discontinua en el Punto de Corte",
       x = "Días Escolares desde el 30 de Mayo de 2022",
       y = "Resultado (Outcome)") +
  theme_minimal()




# Mostrar el conteo de observaciones
print(count_data)

# Realizar la prueba de densidad
rd_density_test <- rddensity(data1$SchoolDaysFromMay302022, c = 0)

# Mostrar resultados de la prueba de densidad
summary(rd_density_test)
#___________________________________________________________________________________________________
#___________________________________________________________________________________________________
#___________________________________________________________________________________________________


#2

# Crear datos simulados para SchoolDaysFromMay302022 y ListedInDropoutReport
set.seed(123)
n <- 500
data1 <- data.frame(
  SchoolDaysFromMay302022 = sample(-30:30, n, replace = TRUE),  # Número de días escolares
  ListedInDropoutReport = rbinom(n, 1, prob = 0.5)               # Variable binaria simulada
)

# Ajustar regresiones a cada lado del cutoff
left_regression <- lm(ListedInDropoutReport ~ SchoolDaysFromMay302022, data = data1 %>% filter(SchoolDaysFromMay302022 < 0))
right_regression <- lm(ListedInDropoutReport ~ SchoolDaysFromMay302022, data = data1 %>% filter(SchoolDaysFromMay302022 >= 0))

# Predecir los valores para el gráfico
data1 <- data1 %>%
  mutate(
    pred_left = ifelse(SchoolDaysFromMay302022 < 0, predict(left_regression, newdata = data1), NA),
    pred_right = ifelse(SchoolDaysFromMay302022 >= 0, predict(right_regression, newdata = data1), NA)
  )

# Graficar los puntos y las regresiones
ggplot(data1, aes(x = SchoolDaysFromMay302022, y = ListedInDropoutReport)) +
  geom_point(alpha = 0.4) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red", size = 1) +  # Línea de corte
  geom_line(aes(y = pred_left), color = "blue", linetype = "solid", size = 1.2) +
  geom_line(aes(y = pred_right), color = "green", linetype = "solid", size = 1.2) +
  labs(title = "Gráfico de Primer Etapa: ListedInDropoutReport vs. SchoolDaysFromMay302022",
       x = "Días Escolares desde el 30 de Mayo de 2022",
       y = "ListedInDropoutReport") +
  theme_minimal()



################B
#install.packages("broom")
library(broom)


# Realizar la regresión controlando por efectos fijos a nivel de escuela
model <- lm(ListedInDropoutReport ~ DroppedOutMay30Before + SchoolDaysFromMay302022 + 
              DroppedOutMay30Before * SchoolDaysFromMay302022 + 
              factor(IDschool), 
            data = data)

# Resumen del modelo
summary(model)

coef_table <- summary(model)$coefficients
selected_coefs <- coef_table[rownames(coef_table) %in% c("DroppedOutMay30Before", 
                                                         "SchoolDaysFromMay302022", 
                                                         "DroppedOutMay30Before:SchoolDaysFromMay302022"), ]
print(selected_coefs)


##########c)

data$DropoutDate <- as.Date(data$DropoutDate)

# Crear columnas para cada día de la semana
data <- data %>%
  mutate(
    Day_Monday = as.integer(wday(DropoutDate) == 2),    # Lunes
    Day_Tuesday = as.integer(wday(DropoutDate) == 3),   # Martes
    Day_Wednesday = as.integer(wday(DropoutDate) == 4),  # Miércoles
    Day_Thursday = as.integer(wday(DropoutDate) == 5),   # Jueves
    Day_Friday = as.integer(wday(DropoutDate) == 6),     # Viernes
    Day_Saturday = as.integer(wday(DropoutDate) == 7),   # Sábado
    Day_Sunday = as.integer(wday(DropoutDate) == 1)      # Domingo
  )



model11 <- lm(ListedInDropoutReport ~ DroppedOutMay30Before + SchoolDaysFromMay302022 + 
              DroppedOutMay30Before * SchoolDaysFromMay302022 + 
              factor(IDschool)+Day_Monday + Day_Tuesday + Day_Wednesday + 
                Day_Thursday + Day_Friday + Day_Saturday + 
                Day_Sunday, 
            data = data)

# Resumen del modelo

coef_table <- summary(model11)$coefficients
selected_coefs <- coef_table[rownames(coef_table) %in% c("DroppedOutMay30Before", 
                                                         "SchoolDaysFromMay302022", 
                                                         "DroppedOutMay30Before:SchoolDaysFromMay302022",
                                                         "Day_Monday","Day_Tuesday","Day_Wednesday",
                                                         "Day_Thursday","Day_Friday", "Day_Saturday",
                                                         "Day_Sunday"),]
print(selected_coefs)

# Gráfico de frecuencia de abandonos por día de la semana
ggplot(data, aes(x = factor(wday(DropoutDate, label = TRUE, abbr = FALSE)))) +
  geom_bar() +
  labs(title = "Frecuencia de Abandonos por Día de la Semana", 
       x = "Día de la Semana", 
       y = "Número de Abandonos") +
  theme_minimal()


###################______________________________________________________________________________
###################______________________________________________________________________________
###################______________________________________________________________________________
#pregunta3 


# Ajustar el modelo de regresión lineal
modelograduado <- lm(EnrolledByAug312022 ~ DroppedOutMay30Before + SchoolDaysFromMay302022 + 
                DroppedOutMay30Before * SchoolDaysFromMay302022 + 
                factor(IDschool)+Day_Monday + Day_Tuesday + Day_Wednesday + 
                Day_Thursday + Day_Friday + Day_Saturday + 
                Day_Sunday, 
              data = data)

coef_table <- summary(modelograduado)$coefficients
selected_coefs <- coef_table[rownames(coef_table) %in% c("DroppedOutMay30Before", 
                                                         "SchoolDaysFromMay302022", 
                                                         "DroppedOutMay30Before:SchoolDaysFromMay302022",
                                                         "Day_Monday","Day_Tuesday","Day_Wednesday",
                                                         "Day_Thursday","Day_Friday", "Day_Saturday",
                                                         "Day_Sunday"),]
print(selected_coefs)
summary(modelograduado)

####################______________________________________________________________________________
###################______________________________________________________________________________
###################______________________________________________________________________________
#pregunta 4

# Gráfico de EnrolledByAug312022
p1 <- ggplot(data, aes(x = SchoolDaysFromMay302022, y = EnrolledByAug312022)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", aes(color = "Left of Cutoff"), data = filter(data, SchoolDaysFromMay302022 < 0)) +
  geom_smooth(method = "lm", aes(color = "Right of Cutoff"), data = filter(data, SchoolDaysFromMay302022 >= 0)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Enrollment by August 31, 2022",
       x = "School Days from May 30, 2022",
       y = "Enrollment",
       color = "Cutoff") +
  theme_minimal()

# Gráfico de GraduatedIn2022
p2 <- ggplot(data, aes(x = SchoolDaysFromMay302022, y = GraduatedIn2022)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", aes(color = "Left of Cutoff"), data = filter(data, SchoolDaysFromMay302022 < 0)) +
  geom_smooth(method = "lm", aes(color = "Right of Cutoff"), data = filter(data, SchoolDaysFromMay302022 >= 0)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Graduation in 2022",
       x = "School Days from May 30, 2022",
       y = "Graduation",
       color = "Cutoff") +
  theme_minimal()

# Mostrar gráficos lado a lado
install.packages('gridExtra')

library(gridExtra)
grid.arrange(p1, p2, ncol = 2)


####################______________________________________________________________________________
###################______________________________________________________________________________
###################______________________________________________________________________________
#pregunta 5

modelo_cuadratico <- lm(EnrolledByAug312022 ~ DroppedOutMay30Before + 
                          SchoolDaysFromMay302022 + 
                          I(SchoolDaysFromMay302022^2) + 
                          DroppedOutMay30Before:I(SchoolDaysFromMay302022) + 
                          DroppedOutMay30Before:I(SchoolDaysFromMay302022^2) +
                          factor(IDschool) +Day_Monday + Day_Tuesday + Day_Wednesday + 
                          Day_Thursday + Day_Friday + Day_Saturday + 
                          Day_Sunday,
                        data = data)

# Resumen del modelo
summary(modelo_cuadratico)

# Extraer los coeficientes relevantes
coef_table <- summary(modelo_cuadratico)$coefficients
selected_coefs <- coef_table[rownames(coef_table) %in% c("DroppedOutMay30Before", 
                                                         "SchoolDaysFromMay302022", 
                                                         "I(SchoolDaysFromMay302022^2)", 
                                                         "DroppedOutMay30Before:I(SchoolDaysFromMay302022)", 
                                                         "DroppedOutMay30Before:I(SchoolDaysFromMay302022^2)",
                                                         "Day_Monday", 
                                                         "Day_Tuesday", 
                                                         "Day_Wednesday", 
                                                         "Day_Thursday", 
                                                         "Day_Friday", 
                                                         "Day_Saturday", 
                                                         "Day_Sunday"),]

print(selected_coefs)

summary(modelo_cuadratico)

####################______________________________________________________________________________
###################______________________________________________________________________________
###################______________________________________________________________________________
#pregunta 6

library(rdd)
library(rdrobust)

unique_values <- length(unique(data$SchoolDaysFromMay302022))
total_values <- length(data$SchoolDaysFromMay302022)


par(mfrow = c(1, 2))  # 1 fila, 2 columnas

# Gráfico cuadrático
rdplot(data$EnrolledByAug312022, data$SchoolDaysFromMay302022, c = 0, p = 2)
title(main = "Proyección Cuadrática: Inscripción por Días Escolares")
mtext("Días Escolares Desde el 30 de Mayo de 2022", side = 1, line = 2)
mtext("Probabilidad de Inscripción al 31 de Agosto", side = 2, line = 2)

# Gráfico cúbico
rdplot(data$EnrolledByAug312022, data$SchoolDaysFromMay302022, c = 0, p = 3)
title(main = "Proyección Cúbica: Inscripción por Días Escolares")
mtext("Días Escolares Desde el 30 de Mayo de 2022", side = 1, line = 2)
mtext("Probabilidad de Inscripción al 31 de Agosto", side = 2, line = 2)

# Restablecer el gráfico a una sola ventana
par(mfrow = c(1, 1))


####################______________________________________________________________________________
###################______________________________________________________________________________
###################______________________________________________________________________________
#pregunta 7

cutoff <- 0  # Definir el punto de corte

# Gráfico de GraduatedIn2021 con proyección lineal a cada lado del cutoff
rdplot(data$GraduatedIn2021, data$SchoolDaysFromMay302022, c = cutoff, p = 1)

# Añadir título y etiquetas de ejes después de crear el gráfico
title(main = "Graduación en 2021 vs. Días Escolares")
mtext("Días Escolares Desde el 30 de Mayo de 2022", side = 1, line = 2)
mtext("Graduados en 2021", side = 2, line = 2)


####################______________________________________________________________________________
###################______________________________________________________________________________
###################______________________________________________________________________________
#pregunta 8


rdplot_with_covariates <- rdrobust(data$GraduatedIn2021, data$SchoolDaysFromMay302022, 
                                   covs = cbind(data$GPAin2021, data$AttendanceIn2021, 
                                                data$Female, data$Migrant))

# Gráfico del modelo ajustado con covariables
rdplot_with_covariates_plot <- rdplot(data$GraduatedIn2021, data$SchoolDaysFromMay302022, 
                                      covs = cbind(data$GPAin2021, data$AttendanceIn2021, 
                                                   data$Female, data$Migrant), c = 0, p = 1)

# Agregar título y etiquetas
title(main = "Graduación en 2021 vs. Días Escolares (con covariables)")
mtext("Días Escolares Desde el 30 de Mayo de 2022", side = 1, line = 2)
mtext("Graduados en 2021", side = 2, line = 2) 

####################______________________________________________________________________________
###################______________________________________________________________________________
###################______________________________________________________________________________
#pregunta 10


# Estimación del efecto de intención de tratar
modelo_itt <- lm(EnrolledByAug312022 ~ ListedInDropoutReport + 
                   SchoolDaysFromMay302022 + 
                   DroppedOutMay30Before : SchoolDaysFromMay302022 + 
                   factor(IDschool) +Day_Monday + Day_Tuesday + Day_Wednesday + 
                   Day_Thursday + Day_Friday + Day_Saturday + 
                   Day_Sunday, 
                 data = data)

# lo busque manualmente en el modelo
itt_estimate <- -0.4838838

summary(modelo_itt)

modelo_first_stage <- lm(ListedInDropoutReport ~ SchoolDaysFromMay302022 + 
                           DroppedOutMay30Before : SchoolDaysFromMay302022 + 
                           factor(IDschool) + 
                           +Day_Monday + Day_Tuesday + Day_Wednesday + 
                           Day_Thursday + Day_Friday + Day_Saturday + 
                           Day_Sunday, 
                         data = data)

# lo busque manualmente en el modelo

first_stage_estimate <- -0.009236359


coeficientes <- summary(modelo_first_stage)$coefficients
coeficientes_df <- as.data.frame(coeficientes)

# Mostrar los coeficientes en un data frame
print(coeficientes_df)



rd_fuzzy_estimate <- itt_estimate / first_stage_estimate
rd_fuzzy_estimate


#################################
library(lfe)

# Estimación del 1st stage
first_stage <- lm(ListedInDropoutReport ~ SchoolDaysFromMay302022 + 
                    DroppedOutMay30Before + 
                    SchoolDaysFromMay302022:DroppedOutMay30Before + 
                    factor(IDschool) + 
                    Day_Monday + Day_Tuesday + Day_Wednesday + 
                    Day_Thursday + Day_Friday + Day_Saturday + 
                    Day_Sunday, 
                  data = data)

summary(first_stage)
data$ListedInDropoutReport_Predicted <- predict(first_stage)
rd_fuzzy <- lm(EnrolledByAug312022 ~ ListedInDropoutReport_Predicted + 
                 SchoolDaysFromMay302022 + 
                 SchoolDaysFromMay302022:DroppedOutMay30Before + 
                 factor(IDschool) + 
                 Day_Monday + Day_Tuesday + Day_Wednesday + 
                 Day_Thursday + Day_Friday + Day_Saturday + 
                 Day_Sunday, 
               data = data)

summary(rd_fuzzy)
