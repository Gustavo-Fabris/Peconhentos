
###################################   Análise SINAN    ############################################3

AUX <- data.frame(Município = BASE_IBGE[which(BASE_IBGE$RS == RS), 3])

AUX$COD_IBGE <- BASE_IBGE[which(BASE_IBGE$RS == RS), 2]

AUX$Populacao <- BASE_IBGE[which(BASE_IBGE$RS == RS), 5]

AUX$RS <- BASE_IBGE[which(BASE_IBGE$RS == RS), 1]

AUX <- AUX[,c(4, 1, 2, 3)]

AUX$Abertas <- NA

AUX$Sem_Evo <- NA

AUX$Trabalho <- NA

Abertas <- PECONHENTO2025 %>%
  filter(is.na(DT_ENCERRA))

for(i in BASE_IBGE[(which(BASE_IBGE$RS == RS)), 2]){
  
  AUX[which(AUX$COD_IBGE == i), 5] <- as.integer(Abertas %>% 
                                                   filter(ANT_MUNIC_ == i) %>%   
                                                   count() 
  )
  
  
  AUX[which(AUX$COD_IBGE == i), 6] <- as.integer(SINAN_PECONHENTOS_2025 %>% 
                                                   filter(ANT_MUNIC_ ==i &
                                                            EVOLUCAO != 1,
                                                          EVOLUCAO != 2,
                                                          EVOLUCAO != 3
                                                   ) %>%   
                                                   count()
  )
  
  AUX[which(AUX$COD_IBGE == i), 7] <- as.integer(SINAN_PECONHENTOS_2025 %>% 
                                                   filter(ANT_MUNIC_ ==i &
                                                            DOENCA_TRA != 1,
                                                          DOENCA_TRA != 2) %>%   
                                                   count()
  )
}

AUX[(nrow(AUX) +1), 4:ncol(AUX)] <- apply(AUX[, 4:ncol(AUX)], 2, sum)

AUX[nrow(AUX), 1] <- "Total"

assign(paste0("RS", RS, "_PECONHENTOS_2025_SINAN_PROB_ENCERRAMENTO"), AUX)

###################################   Análise Inconsistência SINAN    ############################################3

AUX <- data.frame(Município = BASE_IBGE[which(BASE_IBGE$RS == RS), 3])

AUX$COD_IBGE <- BASE_IBGE[which(BASE_IBGE$RS == RS), 2]

AUX$Populacao <- BASE_IBGE[which(BASE_IBGE$RS == RS), 5]

AUX$RS <- BASE_IBGE[which(BASE_IBGE$RS == RS), 1]

AUX <- AUX[,c(4, 1, 2, 3)]

AUX$Botropico_Leve <- NA

AUX$Botropico_Moderado <- NA

AUX$Botropico_Grave <- NA

AUX$Crotalico_Leve <- NA

AUX$Crotalico_Moderado <- NA

AUX$Crotalico_Grave <- NA

AUX$Escorpiônico_Moderado <- NA

AUX$Escorpiônico_Grave <- NA

AUX$Loxoscelico_Moderado <- NA

AUX$Loxoscelico_Grave <- NA

AUX$Foneutrismo_Moderado <- NA

AUX$Foneutrismo_Grave <- NA

AUX$Lonomia_Moderado <- NA

AUX$Lonomia_Grave <- NA

for(i in BASE_IBGE[(which(BASE_IBGE$RS == RS)), 2]){
  
  AUX[which(AUX$COD_IBGE == i), 5] <- as.integer(PECONHENTO2025 %>% 
                                                   filter(ANT_MUNIC_ == i,
                                                          ANI_SERPEN == 1,
                                                          TRA_CLASSI == 1,
                                                          NU_AMPOLAS <= "2" | 
                                                            NU_AMPOLAS >= "4"
                                                   ) %>%   
                                                   count() 
  )
  
  
  AUX[which(AUX$COD_IBGE == i), 6] <- as.integer(SINAN_PECONHENTOS_2025 %>% 
                                                   filter(ANT_MUNIC_ == i &
                                                            ANI_SERPEN == 1 &
                                                            TRA_CLASSI == 2 &
                                                            NU_AMPOLAS <= "4" |
                                                            NU_AMPOLAS >= "8" 
                                                   ) %>%   
                                                   count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 7] <- as.integer(SINAN_PECONHENTOS_2025 %>% 
                                                   filter(ANT_MUNIC_ == i &
                                                            ANI_SERPEN == 1 &
                                                            TRA_CLASSI == 3 &
                                                            NU_AMPOLAS != "12"
                                                   ) %>%   
                                                   count()
  ) 
  
  AUX[which(AUX$COD_IBGE == i), 8] <- as.integer(PECONHENTO2025 %>% 
                                                   filter(ANT_MUNIC_ == i &
                                                            ANI_SERPEN == 2 &
                                                            TRA_CLASSI == 1 &
                                                            NU_AMPOL_1 != "5" 
                                                   ) %>%   
                                                   count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 9] <- as.integer(PECONHENTO2025 %>% 
                                                   filter(ANT_MUNIC_ == i &
                                                            ANI_SERPEN == 2 &
                                                            TRA_CLASSI == 2 &
                                                            NU_AMPOL_1 != "10" 
                                                   ) %>%   
                                                   count() 
  )
  
  
  
  AUX[which(AUX$COD_IBGE == i), 10] <- as.integer(PECONHENTO2025 %>% 
                                                    filter(ANT_MUNIC_ == i &
                                                             ANI_SERPEN == 2 &
                                                             TRA_CLASSI == 3 &
                                                             NU_AMPOL_1 != "20" 
                                                    ) %>%   
                                                    count() 
  ) 
  
  AUX[which(AUX$COD_IBGE == i), 11] <- as.integer(PECONHENTO2025 %>% 
                                                    filter(ANT_MUNIC_ == i,
                                                           TP_ACIDENT == 3,
                                                           TRA_CLASSI == 2,
                                                           NU_AMPOL_9 < "2" |
                                                             NU_AMPOL_9 > "3"
                                                    ) %>%   
                                                    count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 12] <- as.integer(PECONHENTO2025 %>% 
                                                    filter(ANT_MUNIC_ == i,
                                                           TP_ACIDENT == 3,
                                                           TRA_CLASSI == 3,
                                                           NU_AMPOL_9 <= "4" |
                                                             NU_AMPOL_9 >= "6"
                                                    ) %>%   
                                                    count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 13] <- as.integer(PECONHENTO2025 %>% 
                                                    filter(ANT_MUNIC_ == i,
                                                           ANI_ARANHA == 2,
                                                           TRA_CLASSI == 2,
                                                           CON_SOROTE == 2,
                                                           
                                                    ) %>%   
                                                    count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 14] <- as.integer(PECONHENTO2025 %>% 
                                                    filter(ANT_MUNIC_ == i,
                                                           ANI_ARANHA == 2,
                                                           TRA_CLASSI == 3,
                                                           CON_SOROTE == 2
                                                    ) %>%   
                                                    count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 15] <- as.integer(PECONHENTO2025 %>% 
                                                    filter(ANT_MUNIC_ == i,
                                                           ANI_ARANHA == 1,
                                                           TRA_CLASSI == 2,
                                                           CON_SOROTE == 2
                                                    ) %>%   
                                                    count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 16] <- as.integer(PECONHENTO2025 %>% 
                                                    filter(ANT_MUNIC_ == i,
                                                           ANI_ARANHA == 1,
                                                           TRA_CLASSI == 2,
                                                           CON_SOROTE == 2
                                                    ) %>%   
                                                    count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 17] <- as.integer(PECONHENTO2025 %>% 
                                                    filter(ANT_MUNIC_ == i,
                                                           ANI_LAGART == 1,
                                                           TRA_CLASSI == 2,
                                                           CON_SOROTE == 2
                                                    ) %>%   
                                                    count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 18] <- as.integer(PECONHENTO2025 %>% 
                                                    filter(ANT_MUNIC_ == i,
                                                           ANI_LAGART == 1,
                                                           TRA_CLASSI == 3,
                                                           CON_SOROTE == 2
                                                    ) %>%   
                                                    count() 
  )
}

AUX[(nrow(AUX) +1), 4:ncol(AUX)] <- apply(AUX[, 4:ncol(AUX)], 2, sum)

AUX[nrow(AUX), 1] <- "Total"

assign(paste0("RS", RS, "_PECONHENTOS_2025_SINAN_SORO_INCONSISTENCIA"), AUX)
