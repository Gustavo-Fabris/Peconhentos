#######################################################################################################################################
############################################### TABELAS   #############################################################################

##################################  Local da Picada (Ano Corrente)

AUX <- RS22_PECONHENTOS_2025_LOCAL_PICADA_ARANHA[nrow(RS22_PECONHENTOS_2025_LOCAL_PICADA_ARANHA), -c(2, 3, 4)]

AUX[2, ] <- RS22_PECONHENTOS_2025_LOCAL_PICADA_ESCORPIAO[nrow(RS22_PECONHENTOS_2025_LOCAL_PICADA_ESCORPIAO), -c(2, 3, 4)]

AUX[3, ] <- RS22_PECONHENTOS_2025_LOCAL_PICADA_SERPENTE[nrow(RS22_PECONHENTOS_2025_LOCAL_PICADA_SERPENTE), -c(2, 3, 4)]

AUX[4, ] <- RS22_PECONHENTOS_2025_LOCAL_PICADA_LAGARTA[nrow(RS22_PECONHENTOS_2025_LOCAL_PICADA_LAGARTA), -c(2, 3, 4)]

AUX <- as.data.frame(t(AUX[,-1]))

colnames(AUX) <- c("Aranha", "Escorpião", "Serpente", "Lagarta")

AUX[, 5] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
              "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")

AUX <- AUX[, c(5, 1:4)]

RS_PECONHENTOS_TAB_LOCAL_PICADA <- AUX %>% 
  gt() %>%
  tab_header(title = md("**Local da Picada (2025)**")) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Localização",
              columns = c(2:5)) %>%
  cols_align(align = "center", columns = c(2:5)
  ) %>%
  cols_label(V5 = "") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )
  ) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

##################################  Local da Picada (2016 - 2024)

AUX <- RS_Serie_Histórica_Local_da_Picada_Aranha[- c(1, nrow(RS_Serie_Histórica_Local_da_Picada_Aranha)), -c(2, 3, 4)]

AUX <- apply(AUX[, -1], 2, sum)

AUX <- as.data.frame(AUX)

AUX2 <- RS_Serie_Histórica_Local_da_Picada_Escorpiao[- c(1, nrow(RS_Serie_Histórica_Local_da_Picada_Escorpiao)), -c(2, 3, 4)]

AUX[, 2] <- apply(AUX2[, -1], 2, sum)

AUX2 <- RS_Serie_Histórica_Local_da_Picada_Serpente[- c(1, nrow(RS_Serie_Histórica_Local_da_Picada_Serpente)), -c(2, 3, 4)]

AUX[, 3] <- apply(AUX2[, -1], 2, sum)

AUX2 <- RS_Serie_Histórica_Local_da_Picada_Lagarta[- c(1, nrow(RS_Serie_Histórica_Local_da_Picada_Lagarta)), -c(2, 3, 4)]

AUX[, 4] <- apply(AUX2[, -1], 2, sum)

colnames(AUX) <- c("Aranha", "Escorpião", "Serpente", "Lagarta")

AUX[, 5] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
              "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")

AUX <- AUX[, c(5, 1:4)]

RS_PECONHENTOS_TAB_LOCAL_PICADA_HIST <- AUX %>% 
  gt() %>%
  tab_header(title = md("**Local da Picada (2016 - 2024)**")) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Localização",
              columns = c(2:5)) %>%
  cols_align(align = "center", columns = c(2:5)
  ) %>%
  cols_label(V5 = "") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )
  ) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

########################   Tipo de Acidente Histórico   ########################

AUX <- RS_Serie_Historica_Tipo_Acid[-c(1, nrow(RS_Serie_Historica_Tipo_Acid)), - c(2, 3, 4)]

RS_PECONHENTOS_TAB_TIPO_ACID_HIST <- AUX %>%
  gt() %>%
  tab_header(title = md("**Tipo de Acidente Notificado (2016 - 2024)**"),
             subtitle = "(Campo 45 SINAN)") %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Tipo de Acidente",
              columns = c(2:8)) %>%
  cols_align(align = "center", columns = c(2:8)
  ) %>%
  cols_label(RS = "Ano",
             Escorpiao = "Escorpião",
             ignorado = "Ignorado") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )
  ) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

############################### Tipo de acidente SERPENTE (2016 - 2025)    ############################################################

RS_PECONHENTOS_TAB_TIPO_ACID_HIST_Serpente <- RS_Serie_Historica_Tipo_Acid_Serpente[-1, -c(2, 3, 4)] %>%
  gt() %>%
  tab_header(title = md("**Tipo de Acidente Ofídico Notificados (2016 - 2025)**"),
             subtitle = "(Campo 46 SINAN)") %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Tipo de Acidente",
              columns = c(2:7)) %>%
  cols_align(align = "center", columns = c(2:7)
  ) %>%
  cols_label(RS = "Ano",
             Botropico = "Botrópico",
             Elapidico = "Elapídico",
             Laquetico = "Laquético",
             Nao_Peconhenta = "Não Peçonhenta") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )
  ) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

################################ Tipo de acidente ARANHA (2016 - 2025)   ################################################

RS_PECONHENTOS_TAB_TIPO_ACID_HIST_Aranha <- RS_Serie_Historica_Tipo_Acid_Aranha[-1, -c(2, 3, 4)] %>%
  gt() %>%
  tab_header(title = md("**Tipo de Acidente com Aranhas Notificados (2016 - 2025)**"),
             subtitle = "(campo 47 SINAN)") %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)
  ) %>%
  tab_spanner(label = "Tipo de Acidente",
              columns = c(2:6)) %>%
  cols_align(align = "center", columns = c(2:6)
  ) %>%
  cols_label(RS = "Ano",
             Outra_Aranha = "Outras") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )
  ) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

###############################   Tipo de acidente LAGARTA (2016 - 2025)   ##########################################

RS_PECONHENTOS_TAB_TIPO_ACID_HIST_Lagarta <- RS_Serie_Historica_Tipo_Acid_Lagarta[-1, -c(2, 3, 4)] %>%
  gt() %>%
  tab_header(title = md("**Tipo de Acidente com Lagartas Notificados (2016 - 2025)**"),
             subtitle = "(campo 48 SINAN)") %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)
  ) %>%
  tab_spanner(label = "Tipo de Acidente",
              columns = c(2:4)
  ) %>%
  cols_align(align = "center", 
             columns = c(2:4)
  ) %>%
  cols_label(RS = "Ano",
             Outra_Lagarta = "Outras") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )
  ) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

########################################  Caracterização Lugar   ############################3##############################
########################################### Zona de ocorrência   ###########################################################

AUX <- RS_Serie_Historica_Geral[- c(1, nrow(RS_Serie_Historica_Geral)), c(1, 6:9)]

colnames(AUX)[1] <- "Ano"

RS_PECONHENTOS_TAB_ZONA_OCORRENCIA_HIST <- AUX %>%
  gt() %>%
  tab_header(title = md("**Notificações por Zona de Ocorrência (2016 - 2024)**")
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)
  ) %>%
  tab_spanner(label = "Zona de Ocorrência",
              columns = c(2:5)) %>%
  cols_align(align = "center", 
             columns = c(2:5)
  ) %>%
  cols_label(Zona_Urbana = "Urbana",
             Zona_Rural = "Rural",
             Zona_Periurbana = "Periurbana",
             Zona_Ignorados = "Ignorado") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )
  ) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

######################################### Tabela Municípios Zona de Ocorrência  #######################################

RS_PECONHENTOS_TAB_ZONA_OCORRENCIA_Municipios <- RS22_PECONHENTOS_2025_GERAL[-nrow(RS22_PECONHENTOS_2025_GERAL), c(2, 6:9)] %>%
  gt() %>%
  tab_header(title = md("**Notificações por Zona de Ocorrência (2025)**")) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Zona de Ocorrência",
              columns = c(2:5)) %>%
  cols_align(align = "center", columns = c(2:5)) %>%
  cols_label(Zona_Urbana = "Urbana",
             Zona_Rural = "Rural",
             Zona_Periurbana = "Periurbana",
             Zona_Ignorados = "Ignorado") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything())) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

##############################    Caracterização Pessoa   ###############################################################
####################################### Sexo   ##########################################################################

AUX <- RS_Serie_Historica_Geral[-c(1, nrow(RS_Serie_Historica_Geral)), c(1, 10:11)]

RS_PECONHENTOS_TAB_SEXO_HIST <- AUX %>%
  gt() %>%
  tab_header(title = md("**Notificações por Sexo**"),
             subtitle = "Notificações entre 2016 - 2024") %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Sexo",
              columns = c(2:3)) %>%
  cols_align(align = "center", columns = c(2:3)) %>%
  cols_label("RS" = "Ano") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything())) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

###################################   SINAP    ################################################################################

SINAP[,7] <- str_to_upper(SINAP[,7])

###############################################################

AUX <- data.frame(RS = BASE_IBGE[which(BASE_IBGE$RS == RS), 1])

AUX$Municipio <- BASE_IBGE[which(BASE_IBGE$RS == RS), 3]

AUX$COD_IBGE <- BASE_IBGE[which(BASE_IBGE$RS == RS), 2]

AUX$Amostras <- NA

AUX$Causador_acidente <- NA

AUX$Aranha <- NA

AUX$Escorpiao <- NA

AUX$Lagarta <- NA

AUX$Serpente <- NA

AUX$Outros <- NA


###      For Loop para geração da tabela RS22_Extra       ###

for(i in SINAP[, 6]){
  
  AUX[which(AUX$COD_IBGE == i), 4] <- as.integer(SINAP %>% 
                                                   filter(Codigo_IBGE == i  
                                                   ) %>% 
                                                   count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 5] <- as.integer(SINAP %>% 
                                                   filter(Codigo_IBGE == i,
                                                          Causador_acidente == "S"
                                                   ) %>% 
                                                   count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 6] <- as.integer(SINAP %>% 
                                                   filter(Codigo_IBGE == i,
                                                          Animal == "Aranha"
                                                   ) %>% 
                                                   count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 7] <- as.integer(SINAP %>% 
                                                   filter(Codigo_IBGE == i,
                                                          Animal == "Escorpião"
                                                   ) %>% 
                                                   count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 8] <- as.integer(SINAP %>% 
                                                   filter(Codigo_IBGE == i,
                                                          Animal == "Lagartas/Taturana/Orugas"
                                                   ) %>% 
                                                   count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 9] <- as.integer(SINAP %>% 
                                                   filter(Codigo_IBGE == i,
                                                          Animal == "Serpentes"
                                                   ) %>% 
                                                   count() 
  )
  
  AUX[which(AUX$COD_IBGE == i), 10] <- as.integer(SINAP %>% 
                                                    filter(Codigo_IBGE == i,
                                                           Animal == "Outros"
                                                    ) %>% 
                                                    count() 
  )}

SINAP_GERAL <- AUX[-c(1, 3)]

SINAP_GERAL <-replace(SINAP_GERAL, is.na(SINAP_GERAL), "S/E")

##################################   SINAP GERAL   #############################################################################

RS_PECONHENTOS_TAB_SINAP_GERAL <- SINAP_GERAL %>%
  gt() %>%
  tab_header(title = md("**Total de Amostras Encaminhadas por Município**"),
             subtitle = "Amostras encaminhadas entre os anos de 2020 e 2025") %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Animal",
              columns = c(4:8),
              id = "Animal") %>%
  tab_spanner(label = "Amostras Encaminhadas",
              columns = c(2:8),
              id = "AMostras Geral") %>%
  cols_align(align = "center", columns = c(2:8)) %>%
  cols_label(Municipio = "Município",
             Causador_acidente = "Causador de Acidente",
             Escorpiao = "Escorpião") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything())) %>%
  tab_footnote(footnote = "Nota: S/E = Sem Encaminhamentos") %>%
  tab_footnote(footnote = Fonte2) %>%
  tab_options(table.font.size = "small")

#######################################################

AUX <- SINAP[, c(1, 5, 7, 8, 12, 16, 17, 18, 26, 27) ]

AUX <- AUX %>%
  filter(str_detect(AUX$Coleta, "2025")) 

AUX <- AUX %>%
  mutate(Acidente = case_when(Causador_acidente == "S" ~ "Sim",
                              Causador_acidente == "N" ~ "Não"))

AUX <- AUX[, c(1, 3, 4, 11, 7, 8, 9, 10)]

RS_PECONHENTOS_TAB_SINAP_Laudos_1 <- AUX[c(1:25),] %>%
  gt() %>%
  tab_header( title = md("**Amostras de Animais Peçonhentos Encaminhadas ao DVVZI/LABTAX (2025)**")) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  cols_align(align = "center") %>%
  cols_label(Municipio = "Município",
             Genero = "Gênero",
             Especie = "Espécie") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything())) %>%
  tab_footnote(footnote = "Continua") %>%
  tab_footnote(footnote = Fonte2) %>%
  tab_options(table.font.size = "small")

RS_PECONHENTOS_TAB_SINAP_Laudos_2 <- AUX[c(26:nrow(AUX)),] %>%
  gt() %>%
  tab_header( title = md("**Amostras de Animais Peçonhentos Encaminhadas ao DVVZI/LABTAX (2025)**"),
              subtitle = "Continuação") %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  cols_align(align = "center") %>%
  cols_label(Municipio = "Município",
             Genero = "Gênero",
             Especie = "Espécie") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything())) %>%
  tab_footnote(footnote = Fonte2) %>%
  tab_options(table.font.size = "small")

#########################################  Tipo de acidente (2025)   #####################

AUX <- RS22_PECONHENTOS_2025_TIPO_ACID[-nrow(RS22_PECONHENTOS_2025_TIPO_ACID_SERPENTE),-c(1, 3, 4)]

RS_PECONHENTOS_TAB_TIPO_ACID_Municipios <- AUX %>%
  gt() %>%
  tab_header(title = md("**Tipo de Acidente por Município (2025)**")
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Tipo de Acidente",
              columns = c(2:8),
              id = "Animal") %>%
  cols_align(align = "center", columns = c(2:8)) %>%
  cols_label(Município = "Município",
             Escorpiao = "Escorpião",
             ignorado = "Ignorado") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )) %>%
  tab_footnote(footnote = Fonte2) %>%
  tab_options(table.font.size = "small")

#########################################  Tipo de acidente com serpente  Municípios   #####################

AUX <- RS22_PECONHENTOS_2025_TIPO_ACID_SERPENTE[-nrow(RS22_PECONHENTOS_2025_TIPO_ACID_SERPENTE),-c(1, 3, 4)]

RS_PECONHENTOS_TAB_TIPO_ACID_Municipios_Serpente <- AUX %>%
  gt() %>%
  tab_header(title = md("**Tipo de Acidente Ofídico por Município (2025)**")
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Tipo de Acidente",
              columns = c(2:7),
              id = "Animal") %>%
  cols_align(align = "center", columns = c(2:7)) %>%
  cols_label(Município = "Município",
             Botropico = "Botrópico",
             Crotalico = "Crotálico",
             Elapidico = "Elapídico",
             Laquetico = "Laquético",
             Nao_Peconhenta = "Não Peçonhenta") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )) %>%
  tab_footnote(footnote = Fonte2) %>%
  tab_options(table.font.size = "small")

#################################################  Tipo de Aranha / Município

AUX <- RS22_PECONHENTOS_2025_TIPO_ACID_ARANHA[-nrow(RS22_PECONHENTOS_2025_TIPO_ACID_ARANHA),-c(1, 3, 4)]

RS_PECONHENTOS_TAB_TIPO_ACID_Municipios_Aranha <- AUX %>%
  gt() %>%
  tab_header(title = md("**Tipo de Acidente com Aranhas por Município (2025)**")
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Tipo de Acidente",
              columns = c(2:6),
              id = "Animal") %>%
  cols_align(align = "center", columns = c(2:6)) %>%
  cols_label(Município = "Município",
             Outra_Aranha = "Outras") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )) %>%
  tab_footnote(footnote = Fonte2) %>%
  tab_options(table.font.size = "small")

########################################################  Tipo de lagarta / Município

AUX <- RS22_PECONHENTOS_2025_TIPO_ACID_LAGARTA[-nrow(RS22_PECONHENTOS_2025_TIPO_ACID_LAGARTA),-c(1, 3, 4)]

RS_PECONHENTOS_TAB_TIPO_ACID_Municipios_lagarta <- AUX %>%
  gt() %>%
  tab_header(title = md("**Tipo de Acidente com Lagartas por Município (2025)**")
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Tipo de Acidente",
              columns = c(2:4),
              id = "Animal") %>%
  cols_align(align = "center", columns = c(2:4)) %>%
  cols_label(Município = "Município",
             Outra_Lagarta = "Outras") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )) %>%
  tab_footnote(footnote = Fonte2) %>%
  tab_options(table.font.size = "small")

####################   SINAN ENCERRAMENTO

AUX <- RS22_PECONHENTOS_2025_SINAN_PROB_ENCERRAMENTO[- nrow(RS22_PECONHENTOS_2025_SINAN_PROB_ENCERRAMENTO), -c(1, 3, 4)]

RS_PECONHENTOS_TAB_TIPO_SINAN_ENCERRAMENTO <- AUX %>%
  gt() %>%
  tab_header(title = md("**SINAN: Notificações Abertas ou com Encerramento Inadequado (2025)**")
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Campos Inadequados",
              columns = c(2:4),
              id = "Animal") %>%
  cols_align(align = "center", columns = c(2:4)) %>%
  cols_label(Município = "Município",
             Sem_Evo = "Evolução 
             do Caso",
             Trabalho = "Acidente Relacionado 
             ao Trabalho") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )) %>%
  tab_footnote(footnote = Fonte2) %>%
  tab_options(table.font.size = "small")

####################   SINAN Inconsistencia (Serpentes)

AUX <- RS22_PECONHENTOS_2025_SINAN_SORO_INCONSISTENCIA[- nrow(RS22_PECONHENTOS_2025_SINAN_SORO_INCONSISTENCIA), c(2, 5:10)]

RS_PECONHENTOS_TAB_TIPO_SINAN_INCONSISTENCIAS_Serpentes <- AUX %>%
  gt() %>%
  tab_header(title = md("**Fichas com Utilização de Soro Inconsistente com Classificação do Caso (2025)**"),
             subtitle = "Acidentes com serpentes"
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Acidente Botrópico",
              columns = c(2:4),
              id = "Animal1") %>%
  tab_spanner(label = "Acidente Crotálico",
              columns = c(5:7),
              id = "Animal2") %>%
  cols_align(align = "center", columns = c(2:7)) %>%
  cols_label(Município = "Município",
             Botropico_Leve = "Leve",
             Botropico_Moderado = "Moderado",
             Botropico_Grave = "Grave",
             Crotalico_Leve = "Leve",
             Crotalico_Moderado = "Moderado",
             Crotalico_Grave = "Grave") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )) %>%
  tab_footnote(footnote = Fonte2) %>%
  tab_options(table.font.size = "small")

####################   SINAN Inconsistencia (Serpentes)

AUX <- RS22_PECONHENTOS_2025_SINAN_SORO_INCONSISTENCIA[- nrow(RS22_PECONHENTOS_2025_SINAN_SORO_INCONSISTENCIA), c(2, 11:18)]

RS_PECONHENTOS_TAB_TIPO_SINAN_INCONSISTENCIAS_Outros <- AUX %>%
  gt() %>%
  tab_header(title = md("**Fichas com Utilização de Soro Inconsistente com Classificação do Caso (2025)**"),
             subtitle = "Acidentes com escorpiões, aranhas e lagartas."
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Acidente Escorpiônico",
              columns = c(2:3),
              id = "Animal1") %>%
  tab_spanner(label = "Acidente Loxoscélico",
              columns = c(4:5),
              id = "Animal2") %>%
  tab_spanner(label = "Foneutrismo",
              columns = c(6:7),
              id = "Animal3") %>%
  tab_spanner(label = "Lonômia",
              columns = c(8:9),
              id = "Animal4") %>%
  cols_align(align = "center", columns = c(2:9)) %>%
  cols_label(Município = "Município",
             Escorpiônico_Moderado = "Moderado",
             Escorpiônico_Grave = "Grave",
             Loxoscelico_Moderado = "Moderado",
             Loxoscelico_Grave = "Grave",
             Foneutrismo_Moderado = "Moderado",
             Foneutrismo_Grave = "Grave",
             Lonomia_Moderado = "Moderado",
             Lonomia_Grave = "Grave") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )) %>%
  tab_footnote(footnote = Fonte2) %>%
  tab_options(table.font.size = "small")

#####################################   Óbitos   ##################################

AUX <- RS_Serie_Historica_Obitos[-c(1, nrow(RS_Serie_Historica_Obitos)), -c(2, 3, 4)]

RS_PECONHENTOS_TAB_OBITOS_HIST <- AUX %>%
  gt() %>%
  tab_header(title = md("**Óbitos por Acidentes com Animais Peçonhentos (2016 - 2024)**"),
             subtitle = "Casos notificados (município de ocorrência do acidente)"
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Número de Óbitos",
              columns = c(2:7),
              id = "Animal1") %>%
  cols_align(align = "center", columns = c(2:7)) %>%
  cols_label(RS = "Município",
             Escorpiao = "Escorpião") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

######################   Óbitos   Ano corrente   ###################

AUX <- RS22_PECONHENTOS_2025_OBITOS[-nrow(RS22_PECONHENTOS_2025_OBITOS), -c(1, 3, 4)]

RS_PECONHENTOS_TAB_OBITOS <- AUX %>%
  gt() %>%
  tab_header(title = md("**Óbitos por Acidentes com Animais Peçonhentos por Município (2025)**"),
             subtitle = "Casos notificados (município de ocorrência do acidente)"
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Número de Óbitos",
              columns = c(2:7),
              id = "Animal1") %>%
  cols_align(align = "center", columns = c(2:7)) %>%
  cols_label(Município = "Município",
             Escorpiao = "Escorpião") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

###################   Tempo de Atendimento ano corrente   ##########################

AUX <- RS22_PECONHENTOS_2025_TEMPO_ATEND[-nrow(RS22_PECONHENTOS_2025_TEMPO_ATEND), -c(1, 3, 4)]

colnames(AUX)[-1] <- c("0⊢1h", "1⊢3h", "3⊢6h", "6⊢2h", "12⊢4h", "24 ou +h", "Ignorado")

RS_PECONHENTOS_TAB_TEMPO_ATEND <- AUX %>%
  gt() %>%
  tab_header(title = md("**Tempo entre Acidente e Atendimento por Município (2025)**"),
             subtitle = "Casos notificados (município de ocorrência do acidente)"
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Tempo de Atendimento",
              columns = c(2:7),
              id = "Animal1") %>%
  cols_align(align = "center", columns = c(2:7)) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")

###################   Tempo de Atendimento Histórico   ##########################

AUX <- RS_Serie_Histórica_Tempo_de_Atendimento[-c(1, nrow(RS_Serie_Histórica_Tempo_de_Atendimento)), -c(2, 3, 4)]

colnames(AUX)[-1] <- c("0⊢1h", "1⊢3h", "3⊢6h", "6⊢2h", "12⊢4h", "24 ou +h", "Ignorado")

RS_PECONHENTOS_TAB_TEMPO_ATEND_HIST <- AUX %>%
  gt() %>%
  tab_header(title = md("**Tempo entre Acidente e Atendimento por Município (2016 - 2024)**")
  ) %>%
  tab_options(heading.align = "left",
              column_labels.border.top.color = "black",
              column_labels.border.top.width = px(3)) %>%
  tab_spanner(label = "Tempo de Atendimento",
              columns = c(2:8),
              id = "Animal1") %>%
  cols_align(align = "center", columns = c(2:8)) %>%
  cols_label(RS = "Ano") %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything()
            )) %>%
  tab_footnote(footnote = Fonte) %>%
  tab_options(table.font.size = "small")
