                         #########PRUEBA DE NORMALIDAD DE DATOS de 2023 y 2024###########

setwd("~/Documents/TESIS_VENADOS/R_estudio")
#Normalidad datos 2023#
resultados_2023 <- read.csv2("Datos_2023/RESULTS/Resultados_densidad_2023.csv")
resultados_2023_m <- resultados_2023[resultados_2023$Label != "Total", ]
resultado_shapiro_2023 <- shapiro.test(resultados_2023$Densidad)
print(resultado_shapiro_2023)
#resultado: los datos NO siguen una distribucion normal ya que 0.0001661< 0.05

#Normalidad datos 2024#
resultados_2024 <- read.csv2("Datos_2024/RESULTS/Resultados_densidad_2024.csv")
resultados_2024_m <- resultados_2024[resultados_2024$Label != "Total", ]
resultado_shapiro_2024 <- shapiro.test(resultados_2024$Densidad)
print(resultado_shapiro_2024)
#resultado: los datos NO siguen una distribucion normal ya que 0,000001776< 0.05

#.......................................................................................#

                       ########### WILCOXON PARA COMPARACION DE 2023 y 2024 ####

resultados_2023 <- read.csv2("Datos_2023/RESULTS/Resultados_densidad_2023.csv")
resultados_2024 <- read.csv2("Datos_2024/RESULTS/Resultados_densidad_2024.csv")
resultados_2023_m <- resultados_2023[resultados_2023$Label != "TH4-23" & resultados_2023$Label != "Total", ]
resultados_2024_m <- resultados_2024[resultados_2024$Label != "Total", ]
# Prueba de Wilcoxon para comparar las densidades entre 2023 y 2024
resultado_wilcoxon <- wilcox.test(resultados_2023_m$Densidad, resultados_2024_m$Densidad, paired = TRUE)
print(resultado_wilcoxon)
##Con un valor p de 0.8613, puedes concluir que, según los datos de densidad de venados en 2023 y 2024, 
#no hay una diferencia significativa en las distribuciones de densidad entre ambos años.

#.......................................................................................#
library (ggplot2)

               # BOX PLOT DE WILCOXON PARA MUESTRAS PAREADAS DE LOS TRANSECTOS 2023-2024 #
dataf <- rbind(data.frame(año = "2023", Densidad = resultados_2023_m$Densidad),
               data.frame(año = "2024", Densidad = resultados_2024_m$Densidad))
# Graficar el Box Plot con los resultados de Shapiro
binwidth_value <- (max(dataf$Densidad, na.rm = TRUE) - min(dataf$Densidad, na.rm = TRUE)) / 30
  
ggplot(dataf, aes(x = año, y = Densidad, fill = año)) +
    geom_boxplot(outlier.shape = NA, width = 0.6) +  # Box plot sin outliers
    scale_fill_manual(values = c('2023' = "#CAE9FF", '2024' = "#FFB6C1")) +  # Colores personalizados
    geom_dotplot(binaxis = 'y', stackdir = 'center', dotsize = 0.35, fill = "black",position = position_dodge(0.75),
      binwidth = binwidth_value ) + 
    labs(x = "Year", y = "Density (Ind/km²)") +  
    guides(fill = guide_legend(title = "Year")) +  
    theme(
      legend.position = "none",
      legend.background = element_rect(color = "black", size = 0.5),
      legend.margin = margin(10, 10, 10, 10),
      axis.title.x = element_text(size = 35, face = "bold"),
      axis.title.y = element_text(size = 35, face = "bold"),
      axis.text.x = element_text(size = 30),
      axis.text.y = element_text(size = 30),
      plot.margin = margin(20, 30, 20, 30))
#.......................................................................................#
  
                                #Normalidad datos habitats 2023 Y 2024#
#arbustal 2023#
resultados_2023 <- read.csv2("Datos_2023/RESULTS/Resultados_densidad_2023.csv")
resultados_2023_m <- resultados_2023[resultados_2023$Label != "Total", ]
resultado_shapiro_2023 <- shapiro.test(resultados_2023_m$Densidad[1:6])
print(resultado_shapiro_2023)
#resultado: los datos NO siguen una distribucion normal ya que 0.04335 < 0.05

#arenal 2023#
resultado_shapiro_2023 <- shapiro.test(resultados_2023_m$Densidad[7:9])
print(resultado_shapiro_2023)
#resultado: los datos SI siguen una distribucion normal ya que  0.7262 > 0.05

#herbazal 2023#
resultado_shapiro_2023 <- shapiro.test(resultados_2023_m$Densidad[10:27])
print(resultado_shapiro_2023)
#resultado: los datos NO siguen una distribucion normal ya que 0.001572 < 0.05

#arbustal 2024#
resultados_2024 <- read.csv2("Datos_2024/RESULTS/Resultados_densidad_2024.csv") 
resultados_2024_m <- resultados_2024[resultados_2024$Label != "Total", ]
resultado_shapiro_2024 <- shapiro.test(resultados_2024_m$Densidad[1:6])
print(resultado_shapiro_2024)
#resultado: los datos NO siguen una distribucion normal ya que 0.00556 < 0.05

#arenal 2024#
resultado_shapiro_2024 <- shapiro.test(resultados_2024_m$Densidad[7:9])
print(resultado_shapiro_2024)
#resultado: los datos SI siguen una distribucion normal ya que  0.4633 > 0.05

#herbazal 2024#
resultado_shapiro_2024 <- shapiro.test(resultados_2024_m$Densidad[10:26])
print(resultado_shapiro_2024)
#resultado: los datos NO siguen una distribucion normal ya que 0.0001013 < 0.05

#.......................................................................................#

                   ########### KRUSKAL WALLIS PARA COMPARACIÓN DE HABITATS 2023 ####

#Importo mi csv con las densidades de cada transecto y con su etiqueta de habitat
#que les corresponde
density_habitats_2023<-read.csv2("Datos_2023/RESULTS/KW_Resultados_densidad_2023.csv")
#Realizo el kruskal-wallis
kruskal_result <- kruskal.test( Density ~ Region.label,data=density_habitats_2023)
#Presento los resultados en pantalla
print(kruskal_result)
#Un valor de p (0.7103) > a 0.05 indica que no se rechaza la hipótesis nula, 
#es decir que NO hay diferencias significativas entre las medianas de los grupos
#en este caso Kruskal-wallis afirma que las medianas de los grupos son iguales

#.......................................................................................#

                          ######## BOX PLOT DE KRUSKAL WALLIS PARA HABITATS 2023 ######
library(ggplot2)
library(dplyr)
dens_hab_2023_boxplot<-density_habitats_2023
dens_hab_2023_boxplot <- dens_hab_2023_boxplot %>%
  mutate(Region.label = ifelse(Region.label == "arbustal", "Shrubland", Region.label))
dens_hab_2023_boxplot <- dens_hab_2023_boxplot %>%
  mutate(Region.label = ifelse(Region.label == "arenal", "Sandy habitats", Region.label))
dens_hab_2023_boxplot <- dens_hab_2023_boxplot %>%
  mutate(Region.label = ifelse(Region.label == "herbazal", "Grassland", Region.label))

ggplot(dens_hab_2023_boxplot, aes(x = Region.label, y = Density, fill = Region.label)) + 
  geom_boxplot(outlier.shape = NA, width = 0.6) +  # Eliminamos los outliers
  scale_fill_manual(values = c('Shrubland' = "yellowgreen", 
                               'Sandy habitats' = "lemonchiffon", 
                               'Grassland' = "darkseagreen")) + 
  geom_dotplot(binaxis = 'y', stackdir = 'center', dotsize = 0.4, fill = "black", position = position_dodge(0.75)) +  # Aumentamos el tamaño de los puntos
  labs(x = "Habitats", y = "Density (Ind/km²)") + 
  guides(fill = guide_legend(title = "Hábitats")) + 
  theme(
    legend.position = "none",
    legend.background = element_rect(color = "black", size = 0.5),
    legend.margin = margin(10, 10, 10, 10),
    axis.title.x = element_text(size = 35, face = "bold"),
    axis.title.y = element_text(size = 35, face = "bold"),
    axis.text.x = element_text(size = 30),
    axis.text.y = element_text(size = 30),
    plot.margin = margin(20, 30, 20, 30))
#.......................................................................................#

                      ########### KRUSKAL WALLIS PARA COMPARACIÓN DE HABITATS 2024 ########

#Importo mi csv con las densidades de cada transecto y con su etiqueta de habitat
#que les corresponde
density_habitats_2024<-read.csv2("Datos_2024/RESULTS/KW_Resultados_densidad_2024.csv")
#Realizo el kruskal-wallis
kruskal_result <- kruskal.test( Density ~ Region.label,data=density_habitats_2024)
#Presento los resultados en pantalla
print(kruskal_result)
#Un valor de p (0.9202) > a 0.05 indica que no se rechaza la hipótesis nula, 
#es decir que NO hay diferencias significativas entre las medianas de los grupos
#en este caso Kruskal-wallis afirma que las medianas de los grupos son iguales 

#.......................................................................................#
                         
                         ######## BOX PLOT DE KRUSKAL WALLIS PARA HABITATS 2024 ######
library(ggplot2)
library(dplyr)
dens_hab_2024_boxplot<-density_habitats_2024
dens_hab_2024_boxplot <- dens_hab_2024_boxplot %>%
  mutate(Region.label = ifelse(Region.label == "arbustal", "Shrubland", Region.label))
dens_hab_2024_boxplot <- dens_hab_2024_boxplot %>%
  mutate(Region.label = ifelse(Region.label == "arenal", "Sandy habitats", Region.label))
dens_hab_2024_boxplot <- dens_hab_2024_boxplot %>%
  mutate(Region.label = ifelse(Region.label == "herbazal", "Grassland", Region.label))

ggplot(dens_hab_2024_boxplot, aes(x = Region.label, y = Density, fill = Region.label)) + 
  geom_boxplot(outlier.shape = NA, width = 0.6) +  # Eliminamos los outliers
  scale_fill_manual(values = c('Shrubland' = "yellowgreen", 
                               'Sandy habitats' = "lemonchiffon", 
                               'Grassland' = "darkseagreen")) + 
  geom_dotplot(binaxis = 'y', stackdir = 'center', dotsize = 0.4, fill = "black", position = position_dodge(0.75)) +  # Aumentamos el tamaño de los puntos
  labs(x = "Habitats", y = "Density (Ind/km²)") + 
  guides(fill = guide_legend(title = "Habitats")) + 
  theme(
    legend.position = "none",
    legend.background = element_rect(color = "black", size = 0.5),
    legend.margin = margin(10, 10, 10, 10),
    axis.title.x = element_text(size = 35, face = "bold"),
    axis.title.y = element_text(size = 35, face = "bold"),
    axis.text.x = element_text(size = 30),
    axis.text.y = element_text(size = 30),
    plot.margin = margin(20, 30, 20, 30))
#.......................................................................................#                   
                    ######## WILCOXON PARA COMPARACION DE HABITATS EN 2023 Y 2024 ######
                                             #NO TIENE GRAFICA#

#datos_año_habitat <- read.csv2("Datos_2023/RESULTS/WILCOXON_Resultados_densidad_2023_2024_HBE.csv")
#wilcox.test(Densidad ~ Año, data = datos_largos, paired = FALSE)
MW_densidad_2023_HBE <- c(14.15555475, 8.088888426, 12.96296222) # Arbustal, Arenal, Herbazal
MW_densidad_2024_HBE <- c(13.72267589, 6.151544363, 16.65927286) # Arbustal, Arenal, Herbazal

datos_habitats <- data.frame(
  Habitat = c("Arbustal", "Arenal", "Herbazal"),  # Los nombres de los hábitats
  Densidad_2023 = MW_densidad_2023_HBE,           # Densidades de 2023
  Densidad_2024 = MW_densidad_2024_HBE)           # Densidades de 2024
print(datos_habitats)

resultado <- wilcox.test(MW_densidad_2023_HBE, MW_densidad_2024_HBE, paired = TRUE)
print(resultado)
#dado que el valor p = 1 > 0,05, no se puede rechazar la hipótesis nula
#lo que indica que no hay diferencias significativas entre las densidades promedio de los dos años (2023 vs 2024) 
#para los hábitats que estás analizando (arbustal, herbazal y arenal).
                
#.......................................................................................#  
                   
               ########## WILCOXON COMPARACIÓN HERBAZAL ENTRE 2023-2024  ########

#DENSIDADES PARA HERBAZAL 2023
resultados_2023_H <- read.csv2("Datos_2023/RESULTS/Resultados_densidad_2023.csv")
resultados_2023_H <- resultados_2023_H [10:27,]
resultados_2023_H <- resultados_2023_H[resultados_2023_H$Label != "TH4-23" & resultados_2023_H$Label != "Total", ]
resultados_2023_H$año<-c(rep("2023",length(resultados_2023_H$Densidad)))

#DENSIDADES PARA HERBAZAL 2024
resultados_2024_H <- read.csv2("Datos_2024/RESULTS/Resultados_densidad_2024.csv")
resultados_2024_H <- resultados_2024_H [10:27,]
resultados_2024_H <- resultados_2024_H[resultados_2024_H$Label != "Total", ]
resultados_2024_H$año<-c(rep("2024",length(resultados_2024_H$Densidad)))

#WILCOXON
resultado_wilcoxon <- wilcox.test(resultados_2023_H$Densidad, resultados_2024_H$Densidad, paired = TRUE)
print(resultado_wilcoxon)
###Un valor de p (0.9632 > a 0.05 indica que no se rechaza la hipótesis nula, 
#es decir que NO hay diferencias significativas


                      ########## WILCOXON COMPARACIÓN ARENAL ENTRE 2023-2024  ########

#DENSIDADES PARA ARENAL 2023
resultados_2023_E<- read.csv2("Datos_2023/RESULTS/Resultados_densidad_2023.csv")
resultados_2023_E <- resultados_2023_E [7:9,]
resultados_2023_E$año<-c(rep("2023",length(resultados_2023_E$Densidad)))

#DENSIDADES PARA ARENAL 2024
resultados_2024_E<- read.csv2("Datos_2024/RESULTS/Resultados_densidad_2024.csv")
resultados_2024_E <- resultados_2024_E [7:9,]
resultados_2024_E$año<-c(rep("2024",length(resultados_2024_E$Densidad)))

#WILCOXON
resultado_wilcoxon <- wilcox.test(resultados_2023_E$Densidad, resultados_2024_E$Densidad, paired = TRUE)
print(resultado_wilcoxon)
###Un valor de p (0.75) > a 0.05 indica que no se rechaza la hipótesis nula, 
#es decir que NO hay diferencias significativas

                  
                      ########## WILCOXON COMPARACIÓN ARBUSTAL ENTRE 2023-2024  ########

#DENSIDADES PARA ARBUSTAL 2023
resultados_2023_B<- read.csv2("Datos_2023/RESULTS/Resultados_densidad_2023.csv")
resultados_2023_B <- resultados_2023_B [1:6,]
resultados_2023_B$año<-c(rep("2023",length(resultados_2023_B$Densidad)))

#DENSIDADES PARA ARBUSTAL 2024
resultados_2024_B<- read.csv2("Datos_2024/RESULTS/Resultados_densidad_2024.csv")
resultados_2024_B <- resultados_2024_B [1:6,]
resultados_2024_B$año<-c(rep("2024",length(resultados_2024_B$Densidad)))

#WILCOXON
resultado_wilcoxon <- wilcox.test(resultados_2023_B$Densidad, resultados_2024_B$Densidad, paired = TRUE)
print(resultado_wilcoxon)
###Un valor de p (0.4375) > a 0.05 indica que se rechaza la hipótesis nula, 
#es decir que SI hay diferencias significativas

#.....................................................................................................#  

                ######## BOX PLOT DE LOS WILCOXON PARA LOS 3 HABITATS ENTRE 2023 Y 2024 ######
library(tidyr)
library(ggplot2)
density_habitats_2023<-read.csv2("Datos_2023/RESULTS/WILCOXON_Resultados_densidad_2023.csv")
dens_2023 <- density_habitats_2023[density_habitats_2023$Label != "TH4-23", ]
density_habitats_2024<-read.csv2("Datos_2024/RESULTS/WILCOXON_Resultados_densidad_2024.csv")
dens_2024 <- density_habitats_2024[density_habitats_2024$Label != "Total", ]
#UNIR EN UN DATFRAME
names(dens_2023)
names(dens_2024)
combined_data <- rbind(dens_2023, dens_2024)

#cambiar nombres
combined_data<- combined_data %>%
  mutate(Region.label = recode(
    Region.label,
    "ARBUSTAL 2023" = "Shrubland 2023",
    "ARBUSTAL 2024" = "Shrubland 2024",
    "ARENAL 2023"   = "Sandy habitats 2023",
    "ARENAL 2024"   = "Sandy habitats 2024",
    "HERBAZAL 2023" = "Grassland 2023",
    "HERBAZAL 2024" = "Grassland 2024",
    .default   = Region.label
  ))

#grafico
ggplot(combined_data, aes(x = Region.label, y = Density, fill = Region.label)) + 
  geom_boxplot(outlier.shape = NA, width = 0.6) +  # Eliminamos los outliers
  scale_fill_manual(values = c('Shrubland 2023' = "#B5D97A", 
                               'Shrubland 2024' = "#6B8E23",
                               'Sandy habitats 2023' = "#FFFACD", 
                               'Sandy habitats 2024' = "#EEDC82",
                               'Grassland 2023' = "#A3D1B0",
                               'Grassland 2024' = "#2E8B57")) + 
  geom_dotplot(binaxis = 'y', stackdir = 'center', dotsize = 0.2, fill = "black", position = position_dodge(0.75)) +  # Aumentamos el tamaño de los puntos
  labs(x = "Habitats", y = "Density (Ind/km²)") + 
  guides(fill = guide_legend(title = "Habitats")) + 
  theme(
    legend.position = "none",
    legend.background = element_rect(color = "black", size = 0.5),
    legend.margin = margin(5, 5, 5, 5),
    axis.title.x = element_text(size = 35, face = "bold"),
    axis.title.y = element_text(size = 35, face = "bold"),
    axis.text.x = element_text(size = 30),
    axis.text.y = element_text(size = 30),
    plot.margin = margin(10, 10, 10, 10))

#.................................................................................................#  

                                # MEDIANAS Para cada habitat #
median(dataf[dataf$año =="2021", ]$Densidad)
median(dataf[dataf$año =="2022", ]$Densidad)
median(dataf[dataf$año =="2023", ]$Densidad)


                                            # RESUMEN ESTADISTICO #
# 2021 #
library(dplyr)
resultados_2021 <- read.csv2("Resultados_densidad_2021.csv") 
resumen_estadistico_2021 <- summarize(resultados_2021[1:13,],
                                      N = n(),                # Número de observaciones
                                      Media = mean(Densidad), # Media
                                      Mediana = median(Densidad), # Mediana
                                      Moda = as.numeric(names(sort(table(Densidad), decreasing = TRUE)[1])), # Moda
                                      Desviacion_Estandar = sd(Densidad), # Desviación estándar
                                      Minimo = min(Densidad), # Valor mínimo
                                      Maximo = max(Densidad),  # Valor máximo
                                      IQR = IQR(Densidad),      # Rango intercuartílico
                                      Percentil_25 = quantile(Densidad, 0.25), # Percentil 25
                                      Percentil_75 = quantile(Densidad, 0.75)  # Percentil 75
)
print(resumen_estadistico_2021)
write.csv2(resumen_estadistico_2021,file="resumen_2021.csv")

# 2022 #
library(dplyr)
resultados_2022 <- read.csv2("Resultados_densidad_2022.csv") 
resumen_estadistico_2022 <- summarize(resultados_2022[1:7,],
                                      N = n(),                # Número de observaciones
                                      Media = mean(Densidad), # Media
                                      Mediana = median(Densidad), # Mediana
                                      Moda = as.numeric(names(sort(table(Densidad), decreasing = TRUE)[1])), # Moda
                                      Desviacion_Estandar = sd(Densidad), # Desviación estándar
                                      Minimo = min(Densidad), # Valor mínimo
                                      Maximo = max(Densidad),  # Valor máximo
                                      IQR = IQR(Densidad),      # Rango intercuartílico
                                      Percentil_25 = quantile(Densidad, 0.25), # Percentil 25
                                      Percentil_75 = quantile(Densidad, 0.75)  # Percentil 75
)
print(resumen_estadistico_2022)
write.csv2(resumen_estadistico_2022,file="resumen_2022.csv")


# 2023#
library(dplyr)
resultados_2023 <- read.csv2("Resultados_densidad_2023.csv") 
resumen_estadistico_2023 <- summarize(resultados_2023[10:27,],
                                      N = n(),                # Número de observaciones
                                      Media = mean(Densidad), # Media
                                      Mediana = median(Densidad), # Mediana
                                      Moda = as.numeric(names(sort(table(Densidad), decreasing = TRUE)[1])), # Moda
                                      Desviacion_Estandar = sd(Densidad), # Desviación estándar
                                      Minimo = min(Densidad), # Valor mínimo
                                      Maximo = max(Densidad),  # Valor máximo
                                      IQR = IQR(Densidad),      # Rango intercuartílico
                                      Percentil_25 = quantile(Densidad, 0.25), # Percentil 25
                                      Percentil_75 = quantile(Densidad, 0.75)  # Percentil 75
)
print(resumen_estadistico_2023)
write.csv2(resumen_estadistico_2023,file="resumen_2023.csv")

