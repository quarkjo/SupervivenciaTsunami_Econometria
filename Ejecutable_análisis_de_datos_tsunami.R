  # 0. Importar la base de datos "Aldrich_Sawada_replication_dataset" formato STATA
  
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
  