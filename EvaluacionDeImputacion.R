# Cargar dataset
ventas <- read.csv("C:/Users/DANIA-1/Downloads/fact_ventas.csv")

set.seed(123)  # reproducibilidad

# Introducir NAs en 5% de la columna precio_venta_unitario
n <- nrow(ventas)
idx <- sample(1:n, size = 0.05*n)
ventas$precio_venta_unitario[idx] <- NA

# Introducir NAs en metodo_pago
idx2 <- sample(1:n, size = 0.05*n)
ventas$metodo_pago[idx2] <- NA


# Librerías necesarias
# install.packages(c("VIM", "mice", "missForest", "profvis"))
library(VIM)         # KNN imputation
library(mice)        # MICE imputación múltiple
library(missForest)  # Random Forest imputation
library(profvis)     # Para medir tiempos
library(dplyr)

# Preprocesar dataset
ventas$metodo_pago <- as.factor(ventas$metodo_pago)
ventas$canal_venta <- as.factor(ventas$canal_venta)

# Definir función con imputaciones
imputaciones <- function(data) {
  
  # --- 1. Media ---
  data_media <- data
  data_media$precio_venta_unitario[is.na(data_media$precio_venta_unitario)] <- 
    mean(data$precio_venta_unitario, na.rm = TRUE)
  
  # --- 2. Regresión lineal ---
  data_reg <- data
  modelo <- lm(precio_venta_unitario ~ total_venta + cantidad_vendida, data=data, na.action=na.exclude)
  data_reg$precio_venta_unitario[is.na(data_reg$precio_venta_unitario)] <- 
    predict(modelo, newdata=data_reg)[is.na(data_reg$precio_venta_unitario)]
  
  # --- 3. KNN ---
  data_knn <- kNN(data, variable = c("precio_venta_unitario","metodo_pago"), k=5)
  
  # --- 4. MICE ---
  data_mice <- mice(data[, c("precio_venta_unitario","total_venta","cantidad_vendida","metodo_pago")],
                    m=1, maxit=5, method='pmm', seed=123)
  data_mice_complete <- complete(data_mice)
  
  # --- 5. Random Forest ---
  data_rf <- missForest(data[, c("precio_venta_unitario","total_venta","cantidad_vendida","metodo_pago")])
  data_rf_complete <- data_rf$ximp
  
  return(list(
    media=data_media,
    regresion=data_reg,
    knn=data_knn,
    mice=data_mice_complete,
    randomforest=data_rf_complete
  ))
}

# Simulación con 100 datos
ventas_100 <- ventas %>% slice(1:100)

profvis({
  imputaciones(ventas_100)
})


# Simulación con 1000 datos
ventas_1000 <- ventas %>% slice(1:1000)

profvis({
  imputaciones(ventas_1000)
})

# Simulación con 8000 datos
ventas_8000 <- ventas %>% slice(1:8000)

profvis({
  imputaciones(ventas_8000)
})