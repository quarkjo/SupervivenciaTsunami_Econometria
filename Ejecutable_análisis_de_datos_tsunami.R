  # 0. Importar la base de datos "Aldrich_Sawada_replication_dataset" formato STATA e instalar librerias 
install.packages(c("lmtest", "sandwich", "car"))

  
  # 1. Se eliminan 10 regresores de la muestra y se convierte en "Aldrich.Sawada.replication.dataset"
  Aldrich.Sawada.replication.dataset <- Aldrich_Sawada_replication_dataset %>% select(popdensity, avtsunami, imputedmaxbank, propdeadmissflood, percsinglehouseholds, road_p)
  
  # 2. Se eliminan 95 entradas de las cuales "avtsunami = 0" 
  tsu_original <- Aldrich.Sawada.replication.dataset %>% filter(avtsunami > 0)
  
  # 3. Se crea estimado "supervivencia" = 1 - "propdeadmissflood" y se elimina propdeadmissflood
  tsu_original$supervivencia_estimada <- 1 - tsu_original$propdeadmissflood
  tsu_original$propdeadmissflood <- NULL
  
  # 4. Creación del índice d avtsunami - imputedmaxbank = diferencia_muro 
  library(dplyr)
  
  tsu_original <- tsu_original %>%
    mutate(
      diferencia_muro = avtsunami - imputedmaxbank 
    ) 
  tsu_original$avtsunami <- NULL
  tsu_original$imputedmaxbank <- NULL
  
  # 5. Indice_vial_poblacional 
  tsu_original <- tsu_original%>%
    mutate(z_road = as.numeric(scale(road_p)), z_popdensity = as.numeric(scale(popdensity)),indice_vial_poblacional =(z_road + z_popdensity) / 2)
  
  # 5.1 Elimina columnas que se utilizaron para crear el índice 
  tsu_original$popdensity <- NULL
  tsu_original$road_p <- NULL
  tsu_original$z_road <- NULL
  tsu_original$z_popdensity <- NULL
  
  #5.2 Eliminar datos con indice_vial_poblacional = 0 (a causa de falta de datos en road_p)
  library(dplyr)
  
  datos_tsu_limpio <- tsu_original %>%
    filter(!is.na(indice_vial_poblacional))
  View(datos_tsu_limpio)
  
  # 6. Creación del modelo de regresión 
  library(dplyr)
  
  datos_tsu_limpio <- tsu_original %>%
    filter(!is.na(indice_vial_poblacional))
  View(datos_tsu_limpio)
  
  modelo_tsu <- lm(supervivencia_estimada ~ diferencia_muro + percsinglehouseholds + indice_vial_poblacional,
                   data = tsu_original)
  summary(modelo_tsu)
  
  # 7. Análisis de los resultados 
  
  # 7.1 Cáculo de VIF 
  library(car)
  vif(modelo_tsu)
  
  # 7.2 Cálculo errores robustos
  library(lmtest); library(sandwich)
  coeftest(modelo_tsu, vcov = vcovHC(modelo_tsu, type = "HC1"))
  
  # 7.3 R2 , R2 ajustado, y número de muestras evaluadas
  summary(modelo_tsu)$r.squared
  summary(modelo_tsu)$adj.r.squared
  nobs(modelo_tsu)
  
  # Comparación gráfica entre variables 
  # a. Supervivencia_estimada vs. percsinglehouseholds 
  plot(datos_tsu_limpio$percsinglehouseholds, datos_tsu_limpio$supervivencia_estimada,
       pch = 19, col = "steelblue",
       xlab = "Proporción de hogares de una sola persona",
       ylab = "Supervivencia estimada",
       main = "Supervivencia y hogares unipersonales")
  abline(lm(supervivencia_estimada ~ percsinglehouseholds, data = datos_tsu_limpio),
         col = "firebrick", lwd = 2)
  # b. Supervivencia_estimada vs. indice_vial_poblacional 
  plot(datos_tsu_limpio$indice_vial_poblacional, datos_tsu_limpio$supervivencia_estimada,
       pch = 19, col = "steelblue",
       xlab = "Proporción de vías pavimentadas en proporción a la población",
       ylab = "Supervivencia estimada",
       main = "Supervivencia y vias pavimentadas en proporción a la población")
  abline(lm(supervivencia_estimada ~ indice_vial_poblacional, data = datos_tsu_limpio),
         col = "firebrick", lwd = 2)
  # c. Supervivencia_estimada vs. diferencia_muro
  plot(datos_tsu_limpio$diferencia_muro, datos_tsu_limpio$supervivencia_estimada,
       pch = 19, col = "steelblue",
       xlab = "Diferencia entre tamaño de la ola y muro de contención",
       ylab = "Supervivencia estimada",
       main = "Supervivencia y altura que impactó")
  abline(lm(supervivencia_estimada ~ diferencia_muro, data = datos_tsu_limpio),
         col = "firebrick", lwd = 2)
  # d. Altura de la ola vs muro de contención, justificación de índice.
  plot(base_original$avtsunami, base_original$imputedmaxbank,
       pch = 19, col = "steelblue",
       xlab = "Altura de la ola", 
       ylab = "Muro de contención", 
       main = "Altura de la ola vs Muro de contención") 
  abline(lm(imputedmaxbank ~ avtsunami, data = base_original), col = "firebrick", lwd = 2)
  abline(0, 1, lty = 2, col = "gray40")   # diagonal: ola = muro
  legend("topleft", bty = "n",
         legend = c(paste0("r = ", round(cor(base_original$avtsunami, base_original$imputedmaxbank), 2)),
                    "Línea punteada: ola = muro"))
  
  cor.test(base_original$avtsunami, base_original$imputedmaxbank)   # r, intervalo de confianza y valor p
  