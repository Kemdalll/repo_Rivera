library(shiny)
library(shinydashboard)
library(readxl)
library(dplyr)
library(car)
library(nortest)

datos <- read_excel("C:/Users/sagie/Downloads/Comentarios_CHATGPT.xlsx")

#

attach(datos)

#Matriz de dispersion
pairs(satisfaccion ~ velocidad + facilidad + calidad,
      data = datos, lower.panel = NULL)

#Estimación del modelo completo
rlm1<- lm(satisfaccion ~ velocidad + facilidad + calidad, data = datos)
rlm1$coefficients
summary(rlm1)

#Coeficiente de determinacion
confint(rlm1,level=0.95)

#Factores de inflacion de varianza
vif(rlm1)

#Verificación del supuesto de normalidad
#Estadístico Anderson Darling
ad.test(rlm1$residuals)

#### Grafico Q-Q Normal
hist(residuals(rlm1))
qqnorm(residuals(rlm1))
qqline(residuals(rlm1))

