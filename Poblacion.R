install.packages("readxl")
install.packages("car")
install.packages("nortest")
attach(Menudeo)

#Matriz de dispersion
pairs(Tiempo_Y ~ Cartones + Distancia,
      data = Menudeo, lower.panel = NULL)

#Estimación del modelo completo
rlm1<- lm(Tiempo_Y ~ Cartones + Distancia, data = Menudeo)
rlm1$coefficients
summary(rlm1)

confint(rlm1,level=0.95)

qf(0.95,2.12)



library(car)
vif(rlm1)

#Verificación del supuesto de normalidad
#Estadístico Anderson-Darling
library(nortest)
ad.test(rlm1$residuals)

#### Grafico Q-Q Normal
qqnorm(residuals(rlm1))
qqline(residuals(rlm1))

#Valor individual
predict(rlm1, data.frame(Cartones = 20, Distancia = 30),
        level = 0.95,interval = "prediction")