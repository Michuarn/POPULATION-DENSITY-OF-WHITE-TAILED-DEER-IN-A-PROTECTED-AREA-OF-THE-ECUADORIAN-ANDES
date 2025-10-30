par(mfrow = c(1,2), mar = c(5, 4, 2, 1), oma = c(0, 0, 0, 0))
setwd("~/Documents/TESIS_VENADOS/R_estudio/Datos_2023")
transectos_23<-read.csv2("T_2023_dep.csv")
setwd("~/Documents/TESIS_VENADOS/R_estudio/Datos_2024")
transectos_24<-read.csv2("T_2024_dep.csv")

#Grafica del 2023##
cutpoints_23<-seq(0,900,by=50)
hist(transectos_23$distance,xlab= 'Distance (m)', ylab='Frecuency (# observations)',
     main='2023',
     col='#CAE9FF',breaks=cutpoints_23,
     width = 500,
     border = "gray30")


#Grafica del 2024##
cutpoints_24<-seq(0,900,by=50)
hist(transectos_24$distance,xlab= 'Distance (m)', ylab='Frecuency (# observations)',
     main='2024',
     col='#FFB6C1',breaks=cutpoints_24,
     width = 500,
     border = "gray30")
##
par(mfrow = c(1, 1))


#----------------------------------------------------------------------------------------#

                      ############## AJUSTE DE LAS FUNCIONES DETECCIÓN ########

library(readxl)
library(dplyr)
library(Distance)
library(ggplot2)

par(mfrow = c(1,2), mar = c(5, 5, 3, 2), oma = c(0, 0, 1, 0))

#2023#
transectos_2023.model4 <- ds(transectos_23, key='hr', adjustment= 'cos')
#resumen del modelo en relación con la función de detección estimada...
summary(transectos_2023.model4$ddf)
#graficar la función de detección...

plot(transectos_2023.model4, 
     breaks=cutpoints_23, 
     xlab="Distance",
     ylab="Probability of detection",
     main='2023',
     xlim = c(0, 900))

#2024#
transectos_2024.model4 <- ds(transectos_24, key='hr', adjustment= 'cos')
#resumen del modelo en relación con la función de detección estimada...
summary(transectos_2024.model4$ddf)
#graficar la función de detección...
plot(transectos_2024.model4, 
     breaks=cutpoints_24, 
     xlab="Distance",
     ylab="Probability of detection", 
     main='2024',
     xlim = c(0, 900))

#----------------------------------------------------------------------------------------#

                        ############## GRAFICO QQ-PLOT ##############
par(mfrow = c(1,2), mar = c(5, 5, 3, 2), oma = c(0, 0, 1, 0))
 
#Grafica Q-Q...
gds_23<-gof_ds(transectos_2023.model4, main='2023')
#genero un vector de numeros del 0 al 1 para crear una linea...
line_3<-seq(-0.5,1.5,by=0.5)
#ploteo una linea roja sobre el grafico anterior...
lines(line_3,line_3,col='red',lwd=1.3)

#Grafica Q-Q...
gds_24<-gof_ds(transectos_2024.model4, main='2024')
#genero un vector de numeros del 0 al 1 para crear una linea...
line_4<-seq(-0.5,1.5,by=0.5)
#ploteo una linea roja sobre el grafico anterior...
lines(line_4,line_4,col='red',lwd=1.3)

