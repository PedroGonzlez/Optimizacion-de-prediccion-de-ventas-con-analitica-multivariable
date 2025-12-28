#install.packages("corrplot")
library(corrplot)
library(ggplot2)

# Abrir una ventana para seleccionar el archivo CSV manualmente
ruta <- file.choose()

# Leer el archivo CSV seleccionado
datos <- read.csv(ruta, header = TRUE)
#primero obtenemos la matriz con los datos, la cual tiene las dimensiones 674X24
head(datos)

#   Primero realizaremos de manera formal una prueba de hipotesis de esfericidad, para saber si vale la
#pena realizar un analisis de factores, para realizar la prueba de hipotesis, realizaremos la prueba para las variables que son del tipo continuo. 
#para ello, haremos una modificacion en los datos, llamada datos1, para poder realizar la prueba de hipotesis

#   variables del tipo Binario
# Eliminar las columnas "Nivel_Economico", "Norte","Supermercados_Locales"
# En la matriz datos1 se hace una reduccion a una matriz de 674X21
datos1 <- datos[, !colnames(datos) %in% c("Nivel_Economico", "Norte","tienda")]
#head(datos1)
#datos1<-datos[, !colnames(datos) %in% c("tienda")]

#   ahora, quitamos las variables del tipo discreto.
#"Small_HomeImp, Large_HomeImp, High_Clientes,Low_Clientes,Mid_Clientes, Supermercados_Locales, Supermercados_Nacionales, 
#Supermercados_Regionales, Competidores_Locales, Competidores_Nacionales, Competidores_Regionales"
#   Sin embargo, aun hay otras variables a considerar como:

# Extraer las columnas "Venta_Clientes" y "Venta_Descuento" y guardarlas como matrices de 674x1
venta_clientes <- as.matrix(datos1$Venta_Clientes)
venta_descuento <- as.matrix(datos1$Venta_Descuento)

# Verificar la estructura de las nuevas matrices
dim(venta_clientes)
dim(venta_descuento)

datos2 <- datos1 [, !colnames(datos1) %in% c("Venta_Clientes", "Venta_Descuento")]#( "Supermercados_Locales", "Supermercados_Nacionales", 
                                             #"Supermercados_Regionales", "Competidores_Locales", 
                                             #"Competidores_Nacionales", "Competidores_Regionales")]
head(datos2)

# Convertimos la columna "id" en nombres de fila (row names)
rownames(datos2) <- datos2$id

# Eliminamos la columna "Nombre_Tienda" del data frame
datos2 <- datos2[, -1]

#se accede a lainformacion por el id, de la tienda.
datos2["310",]

########################################################################################################
#     Realizamos la prueba de esfericidad de Bartlet
#####################################################################################################
n <- nrow(datos2)
p <- ncol(datos2)
R<-cor(datos2, use = "complete.obs")

# Graficar la matriz de correlación
#corrplot(R, method = "color", type = "upper", 
#         tl.col = "black", tl.srt = 45)

est<- -((n-1)-(2*p+5)/6)*(log(det(R)))
#el valor de est es de 3375.801, lo cual es un valor muy grande, rechazando la prueba de esfericidad de
# Bartlet, por lo que podemos seguir y realizar un analisis de factores
# Definir el nivel de probabilidad (por ejemplo, 0.95 para un intervalo de confianza del 95%)
nivel_probabilidad <- 0.95

# Definir los grados de libertad
grados_libertad <- ((p)**2-p)/2

# Obtener el valor de la chi-cuadrado para el nivel de probabilidad y los grados de libertad dados
valor_chi_cuadrado <- qchisq(nivel_probabilidad, df = grados_libertad)

# Imprimir el resultado de la prueba de hipotesis
if (est > valor_chi_cuadrado) {
  print("Se rechaza la hipótesis nula, entonces se procede a hacer un analisis de factores")
} else {
  print("No se rechaza la hipótesis nula")
}

####################################################################################################
#     Analisis de factores
####################################################################################################
# Realizar la descomposición espectral
espectral <- eigen(R)
lambda<-espectral$values
# Mostrar los valores propios
print("Valores Propios:")
print(lambda)

# Mostrar los vectores propios
#print("Vectores Propios:")
#print(espectral$vectors)

#procedemos a elegir el numero apropiado de componentes, para ello el numero de componentes que expliquen más del 70%
proporcionvarianza <- espectral$values / sum(espectral$values)
var_acumulada <- cumsum(proporcionvarianza)
print("varianza acumulada:")
print(var_acumulada)

# Crear un data frame para ggplot2
df <- data.frame(Componente = 1:length(proporcionvarianza), 
                 Varianza_Explicada = proporcionvarianza, 
                 Varianza_Acumulada = var_acumulada)

# Crear el scree plot usando ggplot2
ggplot(df, aes(x = Componente, y = Varianza_Explicada)) +
  geom_point(color = "blue") +
  geom_line(color = "blue") +
  ggtitle("Scree Plot de la Varianza") +
  xlab("Número de Componentes") +
  ylab("Varianza Explicada") +
  theme_minimal()

# grafico de la varianza acumulada
ggplot(df, aes(x = Componente, y = Varianza_Acumulada)) +
  geom_point(color = "red") +
  geom_line(color = "red") +
  ggtitle("Gráfico de la Varianza Acumulada") +
  xlab("Número de Componentes") +
  ylab("Varianza Acumulada") +
  theme_minimal() +
  geom_hline(yintercept = 0.7, linetype = "dashed", color = "blue") +
  annotate("text", x = 1, y = 0.75, label = "70% Umbral", color = "blue", vjust = -1)

# Encontrar el número de componentes necesarios para alcanzar el 70% de varianza acumulada
numero_componentes <- 0
for (i in 1:length(var_acumulada)) {
  if (var_acumulada[i] > 0.7) {
    numero_componentes <- i
    break
  }
}

# Mostrar el número de componentes necesarios
print(paste("Número de componentes necesarios:", numero_componentes))

#construimos la matriz de cargas
L<-c()
for (i in 1:numero_componentes) {
  L<-c(L,t(matrix(sqrt(espectral$values[i])%*%(espectral$vectors[, i]))))
}
L<-matrix(L, nrow = p)
L


#primero obtenems la estimación, donde consideramos una rotacion varimax
result <- factanal(datos2, factors = numero_componentes, rotation = "varimax")

#print(result)
cargas<-result$loadings
specific_variances <- result$uniquenesses
cargas
specific_variances
