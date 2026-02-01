#####################################################################################################################################
##############################################    Mapas   ###########################################################################

###################################  Municipios que aplicam soro antiescorpiônico  ##################################################

SHAPEFILE_SINAP <- SHAPEFILE_REGIONAL %>% mutate(NUCLEO = case_when(NM_MUNICIP == "IVAIPORÃ" 
                                                                    | NM_MUNICIP == "NOVA TEBAS" 
                                                                    | NM_MUNICIP == "LUNARDELLI"
                                                                    | NM_MUNICIP == "SÃO JOÃO DO IVAÍ"
                                                                    | NM_MUNICIP == "MANOEL RIBAS"
                                                                    | NM_MUNICIP == "MATO RICO"
                                                                    ~ "Rede Descentralizada")
)

RS_PECONHENTOS_MAPA_REDE_SORO_ESC <- ggplot(SHAPEFILE_SINAP) +
  geom_sf(size = 2,
          aes(fill = NUCLEO),
          color = "black") +
  scale_fill_manual(name = "", 
                    values = c("Rede Descentralizada" = "#2F4F4F"),
                    na.value = "#ADD8E6") + 
  coord_sf(expand = FALSE) +
  geom_sf_label(data = SHAPEFILE_SINAP %>% filter(NUCLEO == "Rede Descentralizada"), 
                aes(label = NM_MUNICIP),
                label.padding = unit(0.5, "mm"),
                size = 4,
                position = "identity") +
  labs(title = "Rede Descentralizada para Atendimento de Acidentes Escorpiônicos
22ª Regional de Saúde",
       subtitle = "Municípios que Possuem Soro Antiescorpiônico em sua Rede de Frio",
       y = NULL,
       x = NULL,
       caption = Fonte1) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr")+
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)  
  )

################  DISCRIMINANDO A REDE   ######################################

##########  Ivaiporã

SHAPEFILE_IVAIPORA <- SHAPEFILE_SINAP %>% filter(NM_MUNICIP == "IVAIPORÃ" 
                                                 | NM_MUNICIP == "ARIRANHA DO IVAÍ" 
                                                 | NM_MUNICIP == "ARAPUÃ"
                                                 | NM_MUNICIP == "CRUZMALTINA"
                                                 | NM_MUNICIP == "LIDIANÓPOLIS"
                                                 | NM_MUNICIP == "JARDIM ALEGRE"
                                                 | NM_MUNICIP == "ROSÁRIO DO IVAÍ"
                                                 | NM_MUNICIP == "RIO BRANCO DO IVAÍ" 
)

RS_PECONHENTOS_MAPA_REDE_Ivaipora <- ggplot(SHAPEFILE_IVAIPORA) +
  geom_sf(aes(fill = NUCLEO), 
          color = "black", 
          size = 2) +
  scale_fill_manual(name = "", 
                    values = c("Rede Descentralizada" = "#2F4F4F"),
                    na.value = "#ADD8E6") + 
  coord_sf(expand = FALSE) +
  geom_sf_label(data = SHAPEFILE_IVAIPORA, 
                aes(label = NM_MUNICIP),
                size = 5,
                alpha = 0.5,
                position = "identity") +
  labs(title = "Rede Descentralizada para Atendimento de Acidentes Escorpiônicos
22ª Regional de Saúde",
       subtitle = "Municípios atendidos pelo Núcleo de Administração de Soro Antiescorpiônico de Ivaiporã",
       y = NULL,
       x = NULL,
       caption = Fonte1) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr") +
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)  
  ) 

########################  São João do Ivaí   ##########################

SHAPEFILE_SJI <- SHAPEFILE_SINAP %>% filter(NM_MUNICIP == "SÃO JOÃO DO IVAÍ" |
                                              NM_MUNICIP == "GODOY MOREIRA")

RS_PECONHENTOS_MAPA_REDE_SJI <- ggplot(SHAPEFILE_SJI) +
  geom_sf(aes(fill = NUCLEO), 
          color = "black", 
          size = 2) +
  scale_fill_manual(name = "", 
                    values = c("Rede Descentralizada" = "#2F4F4F"),
                    na.value = "#ADD8E6") + 
  coord_sf(expand = FALSE) +
  geom_sf_label(data = SHAPEFILE_SJI, 
                aes(label = NM_MUNICIP),
                size = 5,
                alpha = 0.5,
                position = "identity") +
  labs(title = "Rede Descentralizada para Atendimento de Acidentes Escorpiônicos
22ª Regional de Saúde",
       subtitle = "Municípios atendidos pelo Núcleo de Administração de Soro Antiescorpiônico de São João do Ivaí",
       y = NULL,
       x = NULL,
       caption = Fonte1) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr") +
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)   
  ) 

##############################   MANOEL RIBAS   ##############################

SHAPEFILE_MRI <- SHAPEFILE_SINAP %>% filter(NM_MUNICIP == "MANOEL RIBAS" |
                                              NM_MUNICIP == "CÂNDIDO DE ABREU" |
                                              NM_MUNICIP == "SANTA MARIA DO OESTE")

RS_PECONHENTOS_MAPA_REDE_MRI <- ggplot(SHAPEFILE_MRI) +
  geom_sf(aes(fill = NUCLEO), 
          color = "black", 
          size = 0.5) +
  scale_fill_manual(name = "", 
                    values = c("Rede Descentralizada" = "#2F4F4F"),
                    na.value = "#ADD8E6") + 
  coord_sf(expand = FALSE) +
  geom_sf_label(data = SHAPEFILE_MRI, 
                aes(label = NM_MUNICIP),
                size = 5,
                alpha = 0.5,
                position = "identity") +
  labs(title = "Rede Descentralizada para Atendimento de Acidentes Escorpiônicos
22ª Regional de Saúde",
       subtitle = "Municípios atendidos pelo Núcleo de Administração de Soro Antiescorpiônico de Manoel Ribas",
       y = NULL,
       x = NULL,
       caption = Fonte1) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr")+
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)    
  ) 

##########################  NOVA TEBAS   ###############################

##############################   NOVA TEBAS   ##############################

SHAPEFILE_NOVA_TEBAS <- SHAPEFILE_SINAP %>% filter(NM_MUNICIP == "NOVA TEBAS")

RS_PECONHENTOS_MAPA_REDE_Nova_Tebas <- ggplot(SHAPEFILE_NOVA_TEBAS) +
  geom_sf(aes(fill = NUCLEO), 
          color = "black", 
          size = 0.5) +
  scale_fill_manual(name = "", 
                    values = c("Rede Descentralizada" = "#2F4F4F"),
                    na.value = "#ADD8E6") + 
  coord_sf(expand = FALSE) +
  geom_sf_label(data = SHAPEFILE_NOVA_TEBAS, 
                aes(label = NM_MUNICIP),
                size = 5,
                alpha = 0.5,
                position = "identity") +
  labs(title = "Rede Descentralizada para Atendimento de Acidentes Escorpiônicos
22ª Regional de Saúde",
       subtitle = "Núcleo de Administração de Soro Antiescorpiônico de Nova Tebas",
       y = NULL,
       x = NULL,
       caption = Fonte1) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr") +
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)   
  ) 

##############################   Mato rico   ##############################

SHAPEFILE_MATO_RICO <- SHAPEFILE_SINAP %>% filter(NM_MUNICIP == "MATO RICO")

RS_PECONHENTOS_MAPA_REDE_Mato_Rico <- ggplot(SHAPEFILE_MATO_RICO) +
  geom_sf(aes(fill = NUCLEO), 
          color = "black", 
          size = 0.5) +
  scale_fill_manual(name = "", 
                    values = c("Rede Descentralizada" = "#2F4F4F"),
                    na.value = "#ADD8E6") + 
  coord_sf(expand = FALSE) +
  geom_sf_label(data = SHAPEFILE_MATO_RICO, 
                aes(label = NM_MUNICIP),
                size = 5,
                alpha = 0.5,
                position = "identity") +
  labs(title = "Rede Descentralizada para Atendimento de Acidentes Escorpiônicos
22ª Regional de Saúde",
       subtitle = "Núcleo de Administração de Soro Antiescorpiônico de Mato Rico",
       y = NULL,
       x = NULL,
       caption = Fonte1) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr") +
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)   
  ) 
###########################  LUNARDELLI   ################################

##########################################################

SHAPEFILE_LUNARDELLI <- SHAPEFILE_SINAP %>% filter(NM_MUNICIP == "LUNARDELLI")

RS_PECONHENTOS_MAPA_REDE_Lunardelli <- ggplot(SHAPEFILE_LUNARDELLI) +
  geom_sf(aes(fill = NUCLEO), 
          color = "black", 
          size = 0.5) +
  scale_fill_manual(name = "", 
                    values = c("Rede Descentralizada" = "#2F4F4F"),
                    na.value = "#ADD8E6") + 
  coord_sf(expand = FALSE) +
  geom_sf_label(data = SHAPEFILE_LUNARDELLI, 
                aes(label = NM_MUNICIP),
                size = 5,
                alpha = 0.5,
                position = "identity") +
  labs(title = "Rede Descentralizada para Atendimento de Acidentes Escorpiônicos
22ª Regional de Saúde",
       subtitle = "Núcleo de Administração de Soro Antiescorpiônico de Lunardelli",
       y = NULL,
       x = NULL,
       caption = Fonte1) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr") +
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)   
  ) 

#######  Municípios que possuem encontro de escorpião amarelo

SHAPEFILE_Escorpiao_Amarelo <- SHAPEFILE_REGIONAL %>% mutate(ESC_AMAR = case_when(NM_MUNICIP == "IVAIPORÃ" 
                                                                                  | NM_MUNICIP == "JARDIM ALEGRE" 
                                                                                  | NM_MUNICIP == "ARIRANHA DO IVAÍ" 
                                                                                  | NM_MUNICIP == "LUNARDELLI"
                                                                                  | NM_MUNICIP == "SÃO JOÃO DO IVAÍ"
                                                                                  | NM_MUNICIP == "MANOEL RIBAS" 
                                                                                  ~ "Registro")
)

RS_PECONHENTOS_MAPA_ESCORPIOES <- ggplot(SHAPEFILE_Escorpiao_Amarelo) +
  geom_sf(size = 1,
          aes(fill = ESC_AMAR),
          color = "black") +
  scale_fill_manual(name = "", 
                    values = c("Registro" = "#9ACD32"),
                    na.value = "#ADD8E6") + 
  coord_sf(expand = FALSE) +
  geom_sf_label(data = SHAPEFILE_Escorpiao_Amarelo %>% filter(ESC_AMAR == "Registro"), 
                aes(label = NM_MUNICIP),
                label.padding = unit(0.5, "mm"),
                size = 4,
                position = "identity") +
  labs(title = "Municípios da 22ª Regional de Saúde com Registro de Escorpiões Amarelos",
       y = NULL,
       x = NULL,
       caption = Fonte1) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr")+
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)    
  ) 

#################################################    Amostras SINAP   2020 - 2025   #######################################

SINAP_GERAL[, 2] <- as.numeric(SINAP_GERAL[, 2])

AUX <- SINAP_GERAL %>% mutate(Cortes = cut(x = Amostras,
                                           breaks = c(0, 10, 20, 30, 40, 50, 60, 70, 80, +Inf),
                                           labels = c("1 - 10", "11 - 20", "21 - 30", "31 - 40", "41 - 50", "51 - 60", "61 - 70", "71 - 80", "> 80")))

SHAPEFILE_SINAP <- left_join(SHAPEFILE_SINAP, AUX, by = c("NM_MUNICIP" = "Municipio"))

SHAPEFILE_SINAP$Cortes <- as.character(SHAPEFILE_SINAP$Cortes)

SHAPEFILE_SINAP$Cortes <-replace(SHAPEFILE_SINAP$Cortes, is.na(SHAPEFILE_SINAP$Cortes), "Sem Encaminhamentos")

RS_PECONHENTOS_MAPA_SINAP_Amostras <- ggplot(SHAPEFILE_SINAP) +
  geom_sf(aes(fill = Cortes),
          size = 0.5,
          color = "black") +
  scale_fill_manual(name = "Nº de Amostras Encaminhadas", values = c("1 - 10" = "#40E0D0",
                                                                     "11 - 20" = "#7FFFD4",
                                                                     "21 - 30" = "#66CDAA",
                                                                     "31 - 40" = "#8FBC8F",
                                                                     "41 - 50" = "#20B2AA",
                                                                     "51 - 60" = "#9ACD32",
                                                                     "61 - 70" = "#228B22",
                                                                     "71 - 80" = "#6B8E23",
                                                                     "> 80" = "#556B2F",
                                                                     "Sem Encaminhamentos" = "red")) +
  labs(title = "Amostras de Animais Peçonhentos Encaminhadas para o LABTAX",
       subtitle = " Número Total de Amostras Encaminhadas (2020 - 2025)",
       caption = Fonte2) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr")+
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)   
  ) 

########################  Total de Tipo de Acidentes por municípios (2020 - 2024)   ##########################

######   Serpente

AUX <- as.data.frame(tapply(RS_Serie_Historica_Tipo_Acid_Municipios$Serpente, RS_Serie_Historica_Tipo_Acid_Municipios$Município, sum))

AUX[, 2] <- rownames(AUX)

colnames(AUX) <- c("Serpente", "Municipio")

AUX <- left_join(SHAPEFILE_REGIONAL, AUX, by = c("NM_MUNICIP" = "Municipio"))

AUX <- AUX %>% mutate(Cortes = cut(x = Serpente,
                                   breaks = c(-Inf, 0, 10, 20, 30, 40, 50, 60, 80, +Inf),
                                   labels = c("0",  "01 - 10", "11 - 20", "21 - 30", "31 - 40", "41 - 50", 
                                              "51 - 60", "61 - 80", "> 80")))


RS_PECONHENTOS_MAP_ACID_SERPENTES_HIST <- ggplot(AUX) +
  geom_sf(aes(fill = Cortes),
          size = 0.5,
          color = "black") +
  scale_fill_manual(name = "Nº de Acidentes", 
                    values = c("0" = "#FEF9F7",
                               "01 - 10" = "#FCECE7",
                               "11 - 20" = "#F9D9CF",
                               "21 - 30" = "#F1AC97",
                               "31 - 40" = "#EE987F",
                               "41 - 50" = "#C78C7A",
                               "51 - 60" = "#B3887C",
                               "61 - 80" = "#A6867D",
                               "> 80"     = "#54342A")
  ) +
  labs(title = "Acidentes com Serpentes Notificados (2016 - 2024)",
       subtitle = "Número Total por Município",
       caption = Fonte) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr") +
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)    
  ) 

######   Aranha

AUX <- as.data.frame(tapply(RS_Serie_Historica_Tipo_Acid_Municipios$Aranha, RS_Serie_Historica_Tipo_Acid_Municipios$Município, sum))

AUX[, 2] <- rownames(AUX)

colnames(AUX) <- c("Aranha", "Municipio")

AUX <- left_join(SHAPEFILE_REGIONAL, AUX, by = c("NM_MUNICIP" = "Municipio"))

AUX <- AUX %>% mutate(Cortes = cut(x = Aranha,
                                   breaks = c(-Inf, 0, 25, 50, 70, 100, 130, 180, 230, 300 +Inf),
                                   labels = c("0",  "01 - 25", "26 - 50", "51 - 70", "71 - 100", 
                                              "101 - 130", "131 - 180", "181 - 230", "> 230")))


RS_PECONHENTOS_MAP_ACID_ARANHAS_HIST <- ggplot(AUX) +
  geom_sf(aes(fill = Cortes),
          size = 0.5,
          color = "black") +
  scale_fill_manual(name = "Nº de Acidentes", 
                    values = c("0" = "#FEF9F7",
                               "01 - 25" = "#FCECE7",
                               "26 - 50" = "#F9D9CF",
                               "51 - 70" = "#F1AC97",
                               "71 - 100" = "#EE987F",
                               "101 - 130" = "#C78C7A",
                               "131 - 180" = "#B3887C",
                               "181 - 230" = "#A6867D",
                               "> 230"     = "#54342A")
  ) +
  labs(title = "Acidentes com Aranhas Notificados (2016 - 2024)",
       subtitle = " Número Total por Município",
       caption = Fonte) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr") +
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)    
  ) 

######   Escorpião

AUX <- as.data.frame(tapply(RS_Serie_Historica_Tipo_Acid_Municipios$Escorpiao, RS_Serie_Historica_Tipo_Acid_Municipios$Município, sum))

AUX[, 2] <- rownames(AUX)

colnames(AUX) <- c("Escorpiao", "Municipio")

AUX <- left_join(SHAPEFILE_REGIONAL, AUX, by = c("NM_MUNICIP" = "Municipio"))

AUX <- AUX %>% mutate(Cortes = cut(x = Escorpiao,
                                   breaks = c(-Inf, 0, 5, 10, 15, 20, 30, 40, 60, 80 +Inf),
                                   labels = c("0",  "01 - 05", "06 - 10", "11 - 15", "16 - 20", 
                                              "21 - 30", "31 - 40", "41 - 60", "> 60")))


RS_PECONHENTOS_MAP_ACID_ESCORPIAO_HIST <- ggplot(AUX) +
  geom_sf(aes(fill = Cortes),
          size = 0.5,
          color = "black") +
  scale_fill_manual(name = "Nº de Acidentes", 
                    values = c("0" = "#FEF9F7",
                               "01 - 05" = "#FCECE7",
                               "06 - 10" = "#F9D9CF",
                               "11 - 15" = "#F1AC97",
                               "16 - 20" = "#EE987F",
                               "21 - 30" = "#C78C7A",
                               "31 - 40" = "#B3887C",
                               "41 - 60" = "#54342A",
                               "> 60"     = "#38221C")
  ) +
  labs(title = "Acidentes com Escorpiões (2016 - 2024)",
       subtitle = " Número Total por Município",
       caption = Fonte) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr") +
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)    
  ) 

######   aBELHAS

AUX <- as.data.frame(tapply(RS_Serie_Historica_Tipo_Acid_Municipios$Abelha, RS_Serie_Historica_Tipo_Acid_Municipios$Município, sum))

AUX[, 2] <- rownames(AUX)

colnames(AUX) <- c("Abelha", "Municipio")

AUX <- left_join(SHAPEFILE_REGIONAL, AUX, by = c("NM_MUNICIP" = "Municipio"))

AUX <- AUX %>% mutate(Cortes = cut(x = Abelha,
                                   breaks = c(-Inf, 0, 5, 10, 20, 30, 40, 50, 55, 60 +Inf),
                                   labels = c("0",  "01 - 05", "06 - 10", "11 - 20", "21 - 30", 
                                              "31 - 60", "61 - 90", "91 - 130", "> 130")))


RS_PECONHENTOS_MAP_ACID_ABELHA_HIST <- ggplot(AUX) +
  geom_sf(aes(fill = Cortes),
          size = 0.5,
          color = "black") +
  scale_fill_manual(name = "Nº de Acidentes", 
                    values = c("0" = "#FEF9F7",
                               "01 - 05" = "#FCECE7",
                               "06 - 10" = "#F9D9CF",
                               "11 - 20" = "#F1AC97",
                               "21 - 30" = "#EE987F",
                               "31 - 60" = "#C78C7A",
                               "61 - 90" = "#B3887C",
                               "91 - 130" = "#54342A",
                               "> 130"     = "#38221C")
  ) +
  labs(title = "Acidentes com Abelhas (2016 - 2024)",
       subtitle = " Frequência absoluta/município",
       caption = Fonte) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr") +
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)  
  ) 

######   Lagarta

AUX <- as.data.frame(tapply(RS_Serie_Historica_Tipo_Acid_Municipios$Lagarta, 
                            RS_Serie_Historica_Tipo_Acid_Municipios$Município, 
                            sum))

AUX[, 2] <- rownames(AUX)

colnames(AUX) <- c("Lagarta", "Municipio")

AUX <- left_join(SHAPEFILE_REGIONAL, AUX, by = c("NM_MUNICIP" = "Municipio"))

AUX <- AUX %>% mutate(Cortes = cut(x = Lagarta,
                                   breaks = c(-Inf, 0, 3, 6, 10, 14, 18, 21, 25, 30 +Inf),
                                   labels = c("0",  "01 - 03", "04 - 06", "07 - 10", "11 - 14", 
                                              "15 - 18", "19 - 21", "22 - 25", "> 25")))


RS_PECONHENTOS_MAP_ACID_LAGARTA_HIST <- ggplot(AUX) +
  geom_sf(aes(fill = Cortes),
          size = 0.5,
          color = "black") +
  scale_fill_manual(name = "Nº de Acidentes", 
                    values = c("0" = "#FEF9F7",
                               "01 - 03" = "#FCECE7",
                               "04 - 06" = "#F9D9CF",
                               "07 - 10" = "#F1AC97",
                               "11 - 14" = "#EE987F",
                               "15 - 18" = "#C78C7A",
                               "19 - 21" = "#B3887C",
                               "22 - 25" = "#54342A",
                               "> 25"     = "#38221C")
  ) +
  labs(title = "Acidentes com Lagartas (2016 - 2024)",
       subtitle = " Número Total por Município",
       caption = Fonte) +
  annotation_scale(location = "br") +
  annotation_north_arrow(which_north = "true",
                         location = "tr") +
  theme(
    legend.position = "bottom",  
    legend.title = element_text(face = "bold",
                                size = 14),  
    legend.text = element_text(size = 14), 
    plot.subtitle = element_text(hjust = 0),
    plot.caption = element_text(size = 12,
                                hjust = 0),
    plot.title = element_text(hjust = 0, 
                              face = "bold", 
                              size = 20)    
  ) 
