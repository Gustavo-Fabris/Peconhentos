###############################       Canais Endêmicos    ############################################################################

#####################################   NOTIFICADOS      #############################################################################

CE_BASE_Notificados[(nrow(CE_BASE_Notificados) +1), 1] <- "2025"
CE_BASE_Notificados[nrow(CE_BASE_Notificados), 2:54] <- as.integer(data.frame(RS22_PECONHENTOS_2025_SE_Notificados[nrow(RS22_PECONHENTOS_2025_SE_Notificados), 2:54]))

#####Utilizando objetos auxiliares porque se transpor o data frame direto ele transforma as variáveis em#############
#####caracter.            NÃO FOI DESCARTADO AINDA OS PERÍODOS EPIDÊMICOS                               #############
##### VERIFICAR SE PODE-SE UTILIZAR A MÉDIA COMO LIMITE INFERIOR.                                       #############

AUX <- CE_BASE_Notificados[, -1]

AUX <- t(AUX)

AUX2 <- CE_BASE_Notificados[, 1]

colnames(AUX) <- AUX2

CE_BASE_Notificados <- as.data.frame(AUX)

CE_BASE_Notificados <- CE_BASE_Notificados[, Anos_Analise]

######Criando a coluna de média no data.frame#####################

CE_BASE_Notificados <- CE_BASE_Notificados %>%
  mutate(Mediana = apply(CE_BASE_Notificados[,1: (ncol(CE_BASE_Notificados)-1)], 1 , median))

######Criando a coluna de Desvio Padrão no data frame###############

CE_BASE_Notificados <- CE_BASE_Notificados %>%
  mutate(Desvio_Padrao = apply(CE_BASE_Notificados[,1: (ncol(CE_BASE_Notificados) -2)], 1 , sd))

###### Criando a coluna de Média + 2(DP)

CE_BASE_Notificados <- CE_BASE_Notificados %>%
  mutate(Lim_Superior = (Mediana + 1.96 * Desvio_Padrao))

CE_BASE_Notificados[, (ncol(CE_BASE_Notificados)+1)] <- rownames(CE_BASE_Notificados)

CE_BASE_Notificados <- CE_BASE_Notificados[, c(ncol(CE_BASE_Notificados), 1:(ncol(CE_BASE_Notificados) -1))]

CE_BASE_Notificados[,1] <- c(1:53)

colnames(CE_BASE_Notificados)[1] <- "Semana_Epidemiológica"

rownames(CE_BASE_Notificados) <- c(1:nrow(CE_BASE_Notificados))

write.csv (CE_BASE_Notificados, 
           paste0("Tabulacoes_R/Peconhentos/RS", RS, "_CE_Notificados.csv"), 
           row.names = FALSE)

AUX_GRAF <- CE_BASE_Notificados[, c(ncol(CE_BASE_Notificados), ncol(CE_BASE_Notificados) -1, ncol(CE_BASE_Notificados) -2)]

###Criando uma coluna de ordem das se para o R não colocar em ordem numérica.

AUX_GRAF$Ordem <- c(1: nrow(CE_BASE_Notificados))

###Puxando o período sazonal atual para o gráfico de linhas

AUX_GRAF$`2025` <- CE_BASE_Notificados$`2025`

AUX_GRAF$Sem_EPI <-as.character(c("01",  "02", "03",  "04",  "05",  "06",  "07", 
                                  "08",  "09",  "10",  "11",  "12",  "13",  "14",  
                                  "15",  "16",  "17",  "18",  "19",  "20",  "21",  
                                  "22",  "23",  "24",  "25",  "26",  "27",  "28",  
                                  "28",  "30",  "31",  "32",  "33", "34",  "35",  
                                  "36",  "37",  "38",  "39",  "40",  "41",  "42",  
                                  "43",  "44",  "45",  "46",  "47",  "48",  "49",  
                                  "50",  "51",  "52",  "53"))

RS_PECONHENTOS_GRAF_CE_Geral <- ggplot(AUX_GRAF, aes(Ordem))  +
  theme(axis.text.x = element_text(angle = 90, 
                                   vjust = .5,
                                   face = "bold",
                                   size = 12)) +
  labs(caption = Fonte,
       title = "Canal Endêmico - Acidentes com Animais Peçonhentos",
       subtitle = paste0("Casos Notificados - ", RS, "ª Regional de Saúde")) +
  theme(
    panel.grid.major = element_line(color = "#C0C0C0"),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "#B22222"),
    plot.title = element_text(face = "bold",
                              size = 24,
                              colour = "#1C1C1C"),
    plot.caption = element_text(hjust = 0, 
                                size = 12),
    plot.subtitle = element_text(size = 12)
  ) +
  geom_area(aes(y = Lim_Superior), 
            fill = "#F0E68C",
            alpha = 0.9) +
  geom_area(aes( y = Mediana), 
            fill = "#556B2F") +
  geom_line(aes( y = `2025`), 
            stat = "identity",
            color = "black", 
            linewidth = 1.5) +
  xlab("Semana Epidemiológica") +
  ylab("Número de Casos") +
  scale_x_continuous(breaks = c(1:53), 
                     label = AUX_GRAF$Sem_EPI) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)))

# #####################################   SERPENTES      #############################################################################
# 
# CE_BASE_SERPENTES_Notificados[(nrow(CE_BASE_SERPENTES_Notificados) +1), 1] <- "2025"
# CE_BASE_SERPENTES_Notificados[nrow(CE_BASE_SERPENTES_Notificados), 2:54] <- as.integer(data.frame(RS22_PECONHENTOS_2025_SE_SERPENTES_Notificados[nrow(RS22_PECONHENTOS_2025_SE_Notificados), 2:54]))
# 
# #####Utilizando objetos auxiliares porque se transpor o data frame direto ele transforma as variáveis em#############
# #####caracter.            NÃO FOI DESCARTADO AINDA OS PERÍODOS EPIDÊMICOS                               #############
# ##### VERIFICAR SE PODE-SE UTILIZAR A MÉDIA COMO LIMITE INFERIOR.                                       #############
# 
# AUX <- CE_BASE_SERPENTES_Notificados[, -1]
# 
# AUX <- t(AUX)
# 
# AUX2 <- CE_BASE_SERPENTES_Notificados[, 1]
# 
# colnames(AUX) <- AUX2
# 
# CE_BASE_SERPENTES_Notificados <- as.data.frame(AUX)
# 
# CE_BASE_SERPENTES_Notificados <- CE_BASE_SERPENTES_Notificados[, Anos_Analise]
# 
# ######Criando a coluna de média no data.frame#####################
# 
# CE_BASE_SERPENTES_Notificados <- CE_BASE_SERPENTES_Notificados %>%
#   mutate(Mediana = apply(CE_BASE_SERPENTES_Notificados[,1: (ncol(CE_BASE_SERPENTES_Notificados)-1)], 1 , median))
# 
# ######Criando a coluna de Desvio Padrão no data frame###############
# 
# CE_BASE_SERPENTES_Notificados <- CE_BASE_SERPENTES_Notificados %>%
#   mutate(Desvio_Padrao = apply(CE_BASE_SERPENTES_Notificados[,1: (ncol(CE_BASE_SERPENTES_Notificados) -2)], 1 , sd))
# 
# ###### Criando a coluna de Média + 2(DP)
# 
# CE_BASE_SERPENTES_Notificados <- CE_BASE_SERPENTES_Notificados %>%
#   mutate(Lim_Superior = (Mediana + 1.96 * Desvio_Padrao))
# 
# CE_BASE_SERPENTES_Notificados[, (ncol(CE_BASE_SERPENTES_Notificados)+1)] <- rownames(CE_BASE_SERPENTES_Notificados)
# 
# CE_BASE_SERPENTES_Notificados <- CE_BASE_SERPENTES_Notificados[, c(ncol(CE_BASE_SERPENTES_Notificados), 1:(ncol(CE_BASE_SERPENTES_Notificados) -1))]
# 
# CE_BASE_SERPENTES_Notificados[,1] <- c(1:53)
# 
# colnames(CE_BASE_SERPENTES_Notificados)[1] <- "Semana_Epidemiológica"
# 
# rownames(CE_BASE_SERPENTES_Notificados) <- c(1:nrow(CE_BASE_SERPENTES_Notificados))
# 
# write.csv (CE_BASE_SERPENTES_Notificados, 
#            paste0("Tabulacoes_R/Peconhentos/RS", RS, "_CE_Notificados.csv"), 
#            row.names = FALSE)
# 
# AUX_GRAF <- CE_BASE_SERPENTES_Notificados[, c(ncol(CE_BASE_SERPENTES_Notificados), ncol(CE_BASE_SERPENTES_Notificados) -1, ncol(CE_BASE_SERPENTES_Notificados) -2)]
# 
# ###Criando uma coluna de ordem das se para o R não colocar em ordem numérica.
# 
# AUX_GRAF$Ordem <- c(1: nrow(CE_BASE_SERPENTES_Notificados))
# 
# ###Puxando o período sazonal atual para o gráfico de linhas
# 
# AUX_GRAF$`2025` <- CE_BASE_SERPENTES_Notificados$`2025`
# 
# AUX_GRAF$Sem_EPI <-as.character(c("01",  "02", "03",  "04",  "05",  "06",  "07", 
#                                   "08",  "09",  "10",  "11",  "12",  "13",  "14",  
#                                   "15",  "16",  "17",  "18",  "19",  "20",  "21",  
#                                   "22",  "23",  "24",  "25",  "26",  "27",  "28",  
#                                   "28",  "30",  "31",  "32",  "33", "34",  "35",  
#                                   "36",  "37",  "38",  "39",  "40",  "41",  "42",  
#                                   "43",  "44",  "45",  "46",  "47",  "48",  "49",  
#                                   "50",  "51",  "52",  "53"))
# 
# RS_PECONHENTOS_GRAF_CE_Serpentes <- ggplot(AUX_GRAF, aes(Ordem))  +
#   theme(axis.text.x = element_text(angle = 90, 
#                                    vjust = .5,
#                                    face = "bold",
#                                    size = 12)) +
#   labs(caption = Fonte,
#        title = "CANAL ENDÊMICO - ACIDENTES COM SERPENTES",
#        subtitle = paste0("Casos Notificados - ", RS, "ª Regional de Saúde")) +
#   theme(
#     panel.grid.major = element_line(color = "#C0C0C0"),
#     panel.grid.minor = element_blank(),
#     panel.background = element_rect(fill = "#B22222"),
#     plot.title = element_text(face = "bold",
#                               size = 24,
#                               colour = "#1C1C1C"),
#     plot.caption = element_text(hjust = 0, size = 12)
#   ) +
#   geom_area(aes(y = Lim_Superior), 
#             fill = "#F0E68C",
#             alpha = 0.9) +
#   geom_area(aes( y = Mediana), 
#             fill = "#556B2F") +
#   geom_line(aes( y = `2025`), 
#             stat = "identity", 
#             color = "black", 
#             linewidth = 1.5) +
#   xlab("Semana Epidemiológica") +
#   ylab("Número de Casos") +
#   scale_x_continuous(breaks = c(1:53), 
#                      label = AUX_GRAF$Sem_EPI) +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.05)))
# 
#####################################   ARANHAS      #############################################################################

CE_BASE_ARANHAS_Notificados[(nrow(CE_BASE_ARANHAS_Notificados) +1), 1] <- "2025"
CE_BASE_ARANHAS_Notificados[nrow(CE_BASE_ARANHAS_Notificados), 2:54] <- as.integer(data.frame(RS22_PECONHENTOS_2025_SE_ARANHAS_Notificados[nrow(RS22_PECONHENTOS_2025_SE_Notificados), 2:54]))

#####Utilizando objetos auxiliares porque se transpor o data frame direto ele transforma as variáveis em#############
#####caracter.            NÃO FOI DESCARTADO AINDA OS PERÍODOS EPIDÊMICOS                               #############
##### VERIFICAR SE PODE-SE UTILIZAR A MÉDIA COMO LIMITE INFERIOR.                                       #############

AUX <- CE_BASE_ARANHAS_Notificados[, -1]

AUX <- t(AUX)

AUX2 <- CE_BASE_ARANHAS_Notificados[, 1]

colnames(AUX) <- AUX2

CE_BASE_ARANHAS_Notificados <- as.data.frame(AUX)

CE_BASE_ARANHAS_Notificados <- CE_BASE_ARANHAS_Notificados[, Anos_Analise]

######Criando a coluna de média no data.frame#####################

CE_BASE_ARANHAS_Notificados <- CE_BASE_ARANHAS_Notificados %>%
  mutate(Mediana = apply(CE_BASE_ARANHAS_Notificados[,1: (ncol(CE_BASE_ARANHAS_Notificados)-1)], 1 , median))

######Criando a coluna de Desvio Padrão no data frame###############

CE_BASE_ARANHAS_Notificados <- CE_BASE_ARANHAS_Notificados %>%
  mutate(Desvio_Padrao = apply(CE_BASE_ARANHAS_Notificados[,1: (ncol(CE_BASE_ARANHAS_Notificados) -2)], 1 , sd))

###### Criando a coluna de Média + 2(DP)

CE_BASE_ARANHAS_Notificados <- CE_BASE_ARANHAS_Notificados %>%
  mutate(Lim_Superior = (Mediana + 1.96 * Desvio_Padrao))

CE_BASE_ARANHAS_Notificados[, (ncol(CE_BASE_ARANHAS_Notificados)+1)] <- rownames(CE_BASE_ARANHAS_Notificados)

CE_BASE_ARANHAS_Notificados <- CE_BASE_ARANHAS_Notificados[, c(ncol(CE_BASE_ARANHAS_Notificados), 1:(ncol(CE_BASE_ARANHAS_Notificados) -1))]

CE_BASE_ARANHAS_Notificados[,1] <- c(1:53)

colnames(CE_BASE_ARANHAS_Notificados)[1] <- "Semana_Epidemiológica"

rownames(CE_BASE_ARANHAS_Notificados) <- c(1:nrow(CE_BASE_ARANHAS_Notificados))

write.csv (CE_BASE_ARANHAS_Notificados, 
           paste0("Tabulacoes_R/Peconhentos/RS", RS, "_CE_Notificados.csv"), 
           row.names = FALSE)

AUX_GRAF <- CE_BASE_ARANHAS_Notificados[, c(ncol(CE_BASE_ARANHAS_Notificados), ncol(CE_BASE_ARANHAS_Notificados) -1, ncol(CE_BASE_ARANHAS_Notificados) -2)]

###Criando uma coluna de ordem das se para o R não colocar em ordem numérica.

AUX_GRAF$Ordem <- c(1: nrow(CE_BASE_ARANHAS_Notificados))

###Puxando o período sazonal atual para o gráfico de linhas

AUX_GRAF$`2025` <- CE_BASE_ARANHAS_Notificados$`2025`

AUX_GRAF$Sem_EPI <-as.character(c("01",  "02", "03",  "04",  "05",  "06",  "07", 
                                  "08",  "09",  "10",  "11",  "12",  "13",  "14",  
                                  "15",  "16",  "17",  "18",  "19",  "20",  "21",  
                                  "22",  "23",  "24",  "25",  "26",  "27",  "28",  
                                  "28",  "30",  "31",  "32",  "33", "34",  "35",  
                                  "36",  "37",  "38",  "39",  "40",  "41",  "42",  
                                  "43",  "44",  "45",  "46",  "47",  "48",  "49",  
                                  "50",  "51",  "52",  "53"))

RS_PECONHENTOS_GRAF_CE_Aranhas <- ggplot(AUX_GRAF, aes(Ordem))  +
  theme(axis.text.x = element_text(angle = 90, 
                                   vjust = .5,
                                   face = "bold",
                                   size = 12)) +
  labs(caption = Fonte,
       title = "Canal Endêmico - Acidentes com Aranhas",
       subtitle = paste0("Casos Notificados - ", RS, "ª Regional de Saúde")) +
  theme(
    panel.grid.major = element_line(color = "#C0C0C0"),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "#B22222"),
    plot.title = element_text(face = "bold",
                              size = 24,
                              colour = "#1C1C1C"),
    plot.caption = element_text(hjust = 0, 
                                size = 12),
    plot.subtitle = element_text(size = 12)
  ) +
  geom_area(aes(y = Lim_Superior), 
            fill = "#F0E68C",
            alpha = 0.9) +
  geom_area(aes( y = Mediana), 
            fill = "#556B2F") +
  geom_line(aes( y = `2025`), 
            stat = "identity", 
            color = "black", 
            linewidth = 1.5) +
  xlab("Semana Epidemiológica") +
  ylab("Número de Casos") +
  scale_x_continuous(breaks = c(1:53), 
                     label = AUX_GRAF$Sem_EPI) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)
  )
  )

# #####################################   ESCORPIÕES     #############################################################################
# 
# CE_BASE_ESCORPIOES_Notificados[(nrow(CE_BASE_ESCORPIOES_Notificados) +1), 1] <- "2025"
# CE_BASE_ESCORPIOES_Notificados[nrow(CE_BASE_ESCORPIOES_Notificados), 2:54] <- as.integer(data.frame(RS22_PECONHENTOS_2025_SE_ESCORPIOES_Notificados[nrow(RS22_PECONHENTOS_2025_SE_Notificados), 2:54]))
# 
# #####Utilizando objetos auxiliares porque se transpor o data frame direto ele transforma as variáveis em#############
# #####caracter.            NÃO FOI DESCARTADO AINDA OS PERÍODOS EPIDÊMICOS                               #############
# ##### VERIFICAR SE PODE-SE UTILIZAR A MÉDIA COMO LIMITE INFERIOR.                                       #############
# 
# AUX <- CE_BASE_ESCORPIOES_Notificados[, -1]
# 
# AUX <- t(AUX)
# 
# AUX2 <- CE_BASE_ESCORPIOES_Notificados[, 1]
# 
# colnames(AUX) <- AUX2
# 
# CE_BASE_ESCORPIOES_Notificados <- as.data.frame(AUX)
# 
# CE_BASE_ESCORPIOES_Notificados <- CE_BASE_ESCORPIOES_Notificados[, Anos_Analise]
# 
# ######Criando a coluna de média no data.frame#####################
# 
# CE_BASE_ESCORPIOES_Notificados <- CE_BASE_ESCORPIOES_Notificados %>%
#   mutate(Mediana = apply(CE_BASE_ESCORPIOES_Notificados[,1: (ncol(CE_BASE_ESCORPIOES_Notificados)-1)], 1 , median))
# 
# ######Criando a coluna de Desvio Padrão no data frame###############
# 
# CE_BASE_ESCORPIOES_Notificados <- CE_BASE_ESCORPIOES_Notificados %>%
#   mutate(Desvio_Padrao = apply(CE_BASE_ESCORPIOES_Notificados[,1: (ncol(CE_BASE_ESCORPIOES_Notificados) -2)], 1 , sd))
# 
# ###### Criando a coluna de Média + 2(DP)
# 
# CE_BASE_ESCORPIOES_Notificados <- CE_BASE_ESCORPIOES_Notificados %>%
#   mutate(Lim_Superior = (Mediana + 1.96 * Desvio_Padrao))
# 
# CE_BASE_ESCORPIOES_Notificados[, (ncol(CE_BASE_ESCORPIOES_Notificados)+1)] <- rownames(CE_BASE_ESCORPIOES_Notificados)
# 
# CE_BASE_ESCORPIOES_Notificados <- CE_BASE_ESCORPIOES_Notificados[, c(ncol(CE_BASE_ESCORPIOES_Notificados), 1:(ncol(CE_BASE_ESCORPIOES_Notificados) -1))]
# 
# CE_BASE_ESCORPIOES_Notificados[,1] <- c(1:53)
# 
# colnames(CE_BASE_ESCORPIOES_Notificados)[1] <- "Semana_Epidemiológica"
# 
# rownames(CE_BASE_ESCORPIOES_Notificados) <- c(1:nrow(CE_BASE_ESCORPIOES_Notificados))
# 
# write.csv (CE_BASE_ESCORPIOES_Notificados, 
#            paste0("Tabulacoes_R/Peconhentos/RS", RS, "_CE_Notificados.csv"), 
#            row.names = FALSE)
# 
# AUX_GRAF <- CE_BASE_ESCORPIOES_Notificados[, c(ncol(CE_BASE_ESCORPIOES_Notificados), ncol(CE_BASE_ESCORPIOES_Notificados) -1, ncol(CE_BASE_ESCORPIOES_Notificados) -2)]
# 
# ###Criando uma coluna de ordem das se para o R não colocar em ordem numérica.
# 
# AUX_GRAF$Ordem <- c(1: nrow(CE_BASE_ESCORPIOES_Notificados))
# 
# ###Puxando o período sazonal atual para o gráfico de linhas
# 
# AUX_GRAF$`2025` <- CE_BASE_ESCORPIOES_Notificados$`2025`
# 
# AUX_GRAF$Sem_EPI <-as.character(c("01",  "02", "03",  "04",  "05",  "06",  "07", 
#                                   "08",  "09",  "10",  "11",  "12",  "13",  "14",  
#                                   "15",  "16",  "17",  "18",  "19",  "20",  "21",  
#                                   "22",  "23",  "24",  "25",  "26",  "27",  "28",  
#                                   "28",  "30",  "31",  "32",  "33", "34",  "35",  
#                                   "36",  "37",  "38",  "39",  "40",  "41",  "42",  
#                                   "43",  "44",  "45",  "46",  "47",  "48",  "49",  
#                                   "50",  "51",  "52",  "53"))
# 
# RS_PECONHENTOS_GRAF_CE_Escorpiao <- ggplot(AUX_GRAF, aes(Ordem))  +
#   theme(axis.text.x = element_text(angle = 90, 
#                                    vjust = .5,
#                                    face = "bold",
#                                    size = 12)) +
#   labs(caption = Fonte,
#        title = "CANAL ENDÊMICO - ACIDENTES COM ESCORPIÕES",
#        subtitle = paste0("Casos Notificados - ", RS, "ª Regional de Saúde")) +
#   theme(
#     panel.grid.major = element_line(color = "#C0C0C0"),
#     panel.grid.minor = element_blank(),
#     panel.background = element_rect(fill = "#B22222"),
#     plot.title = element_text(face = "bold",
#                               size = 24,
#                               colour = "#1C1C1C"),
#     plot.caption = element_text(hjust = 0, size = 12)
#   ) +
#   geom_area(aes(y = Lim_Superior), 
#             fill = "#F0E68C",
#             alpha = 0.9) +
#   geom_area(aes( y = Mediana), 
#             fill = "#556B2F") +
#   geom_line(aes( y = `2025`), 
#             stat = "identity", 
#             color = "black", 
#             linewidth = 1.5) +
#   xlab("Semana Epidemiológica") +
#   ylab("Número de Casos") +
#   scale_x_continuous(breaks = c(1:53), 
#                      label = AUX_GRAF$Sem_EPI) +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.05)
#   )
#   )
# 
# #####################################   ABELHAS     #############################################################################
# 
# CE_BASE_ABELHAS_Notificados[(nrow(CE_BASE_ABELHAS_Notificados) +1), 1] <- "2025"
# CE_BASE_ABELHAS_Notificados[nrow(CE_BASE_ABELHAS_Notificados), 2:54] <- as.integer(data.frame(RS22_PECONHENTOS_2025_SE_ABELHAS_Notificados[nrow(RS22_PECONHENTOS_2025_SE_Notificados), 2:54]))
# 
# #####Utilizando objetos auxiliares porque se transpor o data frame direto ele transforma as variáveis em#############
# #####caracter.            NÃO FOI DESCARTADO AINDA OS PERÍODOS EPIDÊMICOS                               #############
# ##### VERIFICAR SE PODE-SE UTILIZAR A MÉDIA COMO LIMITE INFERIOR.                                       #############
# 
# AUX <- CE_BASE_ABELHAS_Notificados[, -1]
# 
# AUX <- t(AUX)
# 
# AUX2 <- CE_BASE_ABELHAS_Notificados[, 1]
# 
# colnames(AUX) <- AUX2
# 
# CE_BASE_ABELHAS_Notificados <- as.data.frame(AUX)
# 
# CE_BASE_ABELHAS_Notificados <- CE_BASE_ABELHAS_Notificados[, Anos_Analise]
# 
# ######Criando a coluna de média no data.frame#####################
# 
# CE_BASE_ABELHAS_Notificados <- CE_BASE_ABELHAS_Notificados %>%
#   mutate(Mediana = apply(CE_BASE_ABELHAS_Notificados[,1: (ncol(CE_BASE_ABELHAS_Notificados)-1)], 1 , median))
# 
# ######Criando a coluna de Desvio Padrão no data frame###############
# 
# CE_BASE_ABELHAS_Notificados <- CE_BASE_ABELHAS_Notificados %>%
#   mutate(Desvio_Padrao = apply(CE_BASE_ABELHAS_Notificados[,1: (ncol(CE_BASE_ABELHAS_Notificados) -2)], 1 , sd))
# 
# ###### Criando a coluna de Média + 2(DP)
# 
# CE_BASE_ABELHAS_Notificados <- CE_BASE_ABELHAS_Notificados %>%
#   mutate(Lim_Superior = (Mediana + 1.96 * Desvio_Padrao))
# 
# CE_BASE_ABELHAS_Notificados[, (ncol(CE_BASE_ABELHAS_Notificados)+1)] <- rownames(CE_BASE_ABELHAS_Notificados)
# 
# CE_BASE_ABELHAS_Notificados <- CE_BASE_ABELHAS_Notificados[, c(ncol(CE_BASE_ABELHAS_Notificados), 1:(ncol(CE_BASE_ABELHAS_Notificados) -1))]
# 
# CE_BASE_ABELHAS_Notificados[,1] <- c(1:53)
# 
# colnames(CE_BASE_ABELHAS_Notificados)[1] <- "Semana_Epidemiológica"
# 
# rownames(CE_BASE_ABELHAS_Notificados) <- c(1:nrow(CE_BASE_ABELHAS_Notificados))
# 
# write.csv (CE_BASE_ABELHAS_Notificados, 
#            paste0("Tabulacoes_R/Peconhentos/RS", RS, "_CE_Notificados.csv"), 
#            row.names = FALSE)
# 
# AUX_GRAF <- CE_BASE_ABELHAS_Notificados[, c(ncol(CE_BASE_ABELHAS_Notificados), ncol(CE_BASE_ABELHAS_Notificados) -1, ncol(CE_BASE_ABELHAS_Notificados) -2)]
# 
# ###Criando uma coluna de ordem das se para o R não colocar em ordem numérica.
# 
# AUX_GRAF$Ordem <- c(1: nrow(CE_BASE_ABELHAS_Notificados))
# 
# ###Puxando o período sazonal atual para o gráfico de linhas
# 
# AUX_GRAF$`2025` <- CE_BASE_ABELHAS_Notificados$`2025`
# 
# AUX_GRAF$Sem_EPI <-as.character(c("01",  "02", "03",  "04",  "05",  "06",  "07", 
#                                   "08",  "09",  "10",  "11",  "12",  "13",  "14",  
#                                   "15",  "16",  "17",  "18",  "19",  "20",  "21",  
#                                   "22",  "23",  "24",  "25",  "26",  "27",  "28",  
#                                   "28",  "30",  "31",  "32",  "33", "34",  "35",  
#                                   "36",  "37",  "38",  "39",  "40",  "41",  "42",  
#                                   "43",  "44",  "45",  "46",  "47",  "48",  "49",  
#                                   "50",  "51",  "52",  "53"))
# 
# RS_PECONHENTOS_GRAF_CE_Abelha <- ggplot(AUX_GRAF, aes(Ordem))  +
#   theme(axis.text.x = element_text(angle = 90, 
#                                    vjust = .5,
#                                    face = "bold",
#                                    size = 12)) +
#   labs(caption = Fonte,
#        title = "CANAL ENDÊMICO - ACIDENTES COM ABELHAS",
#        subtitle = paste0("Casos Notificados - ", RS, "ª Regional de Saúde")) +
#   theme(
#     panel.grid.major = element_line(color = "#C0C0C0"),
#     panel.grid.minor = element_blank(),
#     panel.background = element_rect(fill = "#B22222"),
#     plot.title = element_text(face = "bold",
#                               size = 24,
#                               colour = "#1C1C1C"),
#     plot.caption = element_text(hjust = 0, 
#                                 size = 12)
#   ) +
#   geom_area(aes(y = Lim_Superior), 
#             fill = "#F0E68C", 
#             alpha = 0.9) +
#   geom_area(aes( y = Mediana), 
#             fill = "#556B2F") +
#   geom_line(aes( y = `2025`), 
#             stat = "identity", 
#             color = "black", 
#             linewidth = 1.5) +
#   xlab("Semana Epidemiológica") +
#   ylab("Número de Casos") +
#   scale_x_continuous(breaks = c(1:53), 
#                      label = AUX_GRAF$Sem_EPI) +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.05)
#   )
#   )
# 
# #####################################   LAGARTAS     #############################################################################
# 
# CE_BASE_LAGARTAS_Notificados[(nrow(CE_BASE_LAGARTAS_Notificados) +1), 1] <- "2025"
# CE_BASE_LAGARTAS_Notificados[nrow(CE_BASE_LAGARTAS_Notificados), 2:54] <- as.integer(data.frame(RS22_PECONHENTOS_2025_SE_LAGARTAS_Notificados[nrow(RS22_PECONHENTOS_2025_SE_Notificados), 2:54]))
# 
# #####Utilizando objetos auxiliares porque se transpor o data frame direto ele transforma as variáveis em#############
# #####caracter.            NÃO FOI DESCARTADO AINDA OS PERÍODOS EPIDÊMICOS                               #############
# ##### VERIFICAR SE PODE-SE UTILIZAR A MÉDIA COMO LIMITE INFERIOR.                                       #############
# 
# AUX <- CE_BASE_LAGARTAS_Notificados[, -1]
# 
# AUX <- t(AUX)
# 
# AUX2 <- CE_BASE_LAGARTAS_Notificados[, 1]
# 
# colnames(AUX) <- AUX2
# 
# CE_BASE_LAGARTAS_Notificados <- as.data.frame(AUX)
# 
# CE_BASE_LAGARTAS_Notificados <- CE_BASE_LAGARTAS_Notificados[, Anos_Analise]
# 
# ######Criando a coluna de média no data.frame#####################
# 
# CE_BASE_LAGARTAS_Notificados <- CE_BASE_LAGARTAS_Notificados %>%
#   mutate(Mediana = apply(CE_BASE_LAGARTAS_Notificados[,1: (ncol(CE_BASE_LAGARTAS_Notificados)-1)], 1 , median))
# 
# ######Criando a coluna de Desvio Padrão no data frame###############
# 
# CE_BASE_LAGARTAS_Notificados <- CE_BASE_LAGARTAS_Notificados %>%
#   mutate(Desvio_Padrao = apply(CE_BASE_LAGARTAS_Notificados[,1: (ncol(CE_BASE_LAGARTAS_Notificados) -2)], 1 , sd))
# 
# ###### Criando a coluna de Média + 2(DP)
# 
# CE_BASE_LAGARTAS_Notificados <- CE_BASE_LAGARTAS_Notificados %>%
#   mutate(Lim_Superior = (Mediana + 1.96 * Desvio_Padrao))
# 
# CE_BASE_LAGARTAS_Notificados[, (ncol(CE_BASE_LAGARTAS_Notificados)+1)] <- rownames(CE_BASE_LAGARTAS_Notificados)
# 
# CE_BASE_LAGARTAS_Notificados <- CE_BASE_LAGARTAS_Notificados[, c(ncol(CE_BASE_LAGARTAS_Notificados), 1:(ncol(CE_BASE_LAGARTAS_Notificados) -1))]
# 
# CE_BASE_LAGARTAS_Notificados[,1] <- c(1:53)
# 
# colnames(CE_BASE_LAGARTAS_Notificados)[1] <- "Semana_Epidemiológica"
# 
# rownames(CE_BASE_LAGARTAS_Notificados) <- c(1:nrow(CE_BASE_LAGARTAS_Notificados))
# 
# write.csv (CE_BASE_LAGARTAS_Notificados, 
#            paste0("Tabulacoes_R/Peconhentos/RS", RS, "_CE_Notificados.csv"), 
#            row.names = FALSE)
# 
# AUX_GRAF <- CE_BASE_LAGARTAS_Notificados[, c(ncol(CE_BASE_LAGARTAS_Notificados), ncol(CE_BASE_LAGARTAS_Notificados) -1, ncol(CE_BASE_LAGARTAS_Notificados) -2)]
# 
# ###Criando uma coluna de ordem das se para o R não colocar em ordem numérica.
# 
# AUX_GRAF$Ordem <- c(1: nrow(CE_BASE_LAGARTAS_Notificados))
# 
# ###Puxando o período sazonal atual para o gráfico de linhas
# 
# AUX_GRAF$`2025` <- CE_BASE_LAGARTAS_Notificados$`2025`
# 
# AUX_GRAF$Sem_EPI <-as.character(c("01",  "02", "03",  "04",  "05",  "06",  "07", 
#                                   "08",  "09",  "10",  "11",  "12",  "13",  "14",  
#                                   "15",  "16",  "17",  "18",  "19",  "20",  "21",  
#                                   "22",  "23",  "24",  "25",  "26",  "27",  "28",  
#                                   "28",  "30",  "31",  "32",  "33", "34",  "35",  
#                                   "36",  "37",  "38",  "39",  "40",  "41",  "42",  
#                                   "43",  "44",  "45",  "46",  "47",  "48",  "49",  
#                                   "50",  "51",  "52",  "53"))
# 
# RS_PECONHENTOS_GRAF_CE_Lagarta <- ggplot(AUX_GRAF, aes(Ordem))  +
#   theme(axis.text.x = element_text(angle = 90, 
#                                    vjust = .5,
#                                    face = "bold",
#                                    size = 12)) +
#   labs(caption = Fonte,
#        title = "CANAL ENDÊMICO - ACIDENTES COM LAGARTAS",
#        subtitle = paste0("Casos Notificados - ", RS, "ª Regional de Saúde")) +
#   theme(
#     panel.grid.major = element_line(color = "#C0C0C0"),
#     panel.grid.minor = element_blank(),
#     panel.background = element_rect(fill = "#B22222"),
#     plot.title = element_text(face = "bold",
#                               size = 24,
#                               colour = "#1C1C1C"),
#     plot.caption = element_text(hjust = 0, size = 12)
#   ) +
#   geom_area(aes(y = Lim_Superior), 
#             fill = "#F0E68C", 
#             alpha = 0.9) +
#   geom_area(aes( y = Mediana), 
#             fill = "#556B2F") +
#   geom_line(aes( y = `2025`), 
#             stat = "identity", 
#             color = "black", 
#             linewidth = 1.5) +
#   xlab("Semana Epidemiológica") +
#   ylab("Número de Casos") +
#   scale_x_continuous(breaks = c(1:53), 
#                      label = AUX_GRAF$Sem_EPI) +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.05)
#   )
#   )
# 
# #####################################   OUTROS     #############################################################################
# 
# CE_BASE_OUTROS_Notificados[(nrow(CE_BASE_OUTROS_Notificados) +1), 1] <- "2025"
# CE_BASE_OUTROS_Notificados[nrow(CE_BASE_OUTROS_Notificados), 2:54] <- as.integer(data.frame(RS22_PECONHENTOS_2025_SE_OUTROS_Notificados[nrow(RS22_PECONHENTOS_2025_SE_Notificados), 2:54]))
# 
# #####Utilizando objetos auxiliares porque se transpor o data frame direto ele transforma as variáveis em#############
# #####caracter.            NÃO FOI DESCARTADO AINDA OS PERÍODOS EPIDÊMICOS                               #############
# ##### VERIFICAR SE PODE-SE UTILIZAR A MÉDIA COMO LIMITE INFERIOR.                                       #############
# 
# AUX <- CE_BASE_OUTROS_Notificados[, -1]
# 
# AUX <- t(AUX)
# 
# AUX2 <- CE_BASE_OUTROS_Notificados[, 1]
# 
# colnames(AUX) <- AUX2
# 
# CE_BASE_OUTROS_Notificados <- as.data.frame(AUX)
# 
# CE_BASE_OUTROS_Notificados <- CE_BASE_OUTROS_Notificados[, Anos_Analise]
# 
# ######Criando a coluna de média no data.frame#####################
# 
# CE_BASE_OUTROS_Notificados <- CE_BASE_OUTROS_Notificados %>%
#   mutate(Mediana = apply(CE_BASE_OUTROS_Notificados[,1: (ncol(CE_BASE_OUTROS_Notificados)-1)], 1 , median))
# 
# ######Criando a coluna de Desvio Padrão no data frame###############
# 
# CE_BASE_OUTROS_Notificados <- CE_BASE_OUTROS_Notificados %>%
#   mutate(Desvio_Padrao = apply(CE_BASE_OUTROS_Notificados[,1: (ncol(CE_BASE_OUTROS_Notificados) -2)], 1 , sd))
# 
# ###### Criando a coluna de Média + 2(DP)
# 
# CE_BASE_OUTROS_Notificados <- CE_BASE_OUTROS_Notificados %>%
#   mutate(Lim_Superior = (Mediana + 1.96 * Desvio_Padrao))
# 
# CE_BASE_OUTROS_Notificados[, (ncol(CE_BASE_OUTROS_Notificados)+1)] <- rownames(CE_BASE_OUTROS_Notificados)
# 
# CE_BASE_OUTROS_Notificados <- CE_BASE_OUTROS_Notificados[, c(ncol(CE_BASE_OUTROS_Notificados), 1:(ncol(CE_BASE_OUTROS_Notificados) -1))]
# 
# CE_BASE_OUTROS_Notificados[,1] <- c(1:53)
# 
# colnames(CE_BASE_OUTROS_Notificados)[1] <- "Semana_Epidemiológica"
# 
# rownames(CE_BASE_OUTROS_Notificados) <- c(1:nrow(CE_BASE_OUTROS_Notificados))
# 
# write.csv (CE_BASE_OUTROS_Notificados, 
#            paste0("Tabulacoes_R/Peconhentos/RS", RS, "_CE_Notificados.csv"), 
#            row.names = FALSE)
# 
# AUX_GRAF <- CE_BASE_OUTROS_Notificados[, c(ncol(CE_BASE_OUTROS_Notificados), ncol(CE_BASE_OUTROS_Notificados) -1, ncol(CE_BASE_OUTROS_Notificados) -2)]
# 
# ###Criando uma coluna de ordem das se para o R não colocar em ordem numérica.
# 
# AUX_GRAF$Ordem <- c(1: nrow(CE_BASE_OUTROS_Notificados))
# 
# ###Puxando o período sazonal atual para o gráfico de linhas
# 
# AUX_GRAF$`2025` <- CE_BASE_OUTROS_Notificados$`2025`
# 
# AUX_GRAF$Sem_EPI <-as.character(c("01",  "02", "03",  "04",  "05",  "06",  "07", 
#                                   "08",  "09",  "10",  "11",  "12",  "13",  "14",  
#                                   "15",  "16",  "17",  "18",  "19",  "20",  "21",  
#                                   "22",  "23",  "24",  "25",  "26",  "27",  "28",  
#                                   "28",  "30",  "31",  "32",  "33", "34",  "35",  
#                                   "36",  "37",  "38",  "39",  "40",  "41",  "42",  
#                                   "43",  "44",  "45",  "46",  "47",  "48",  "49",  
#                                   "50",  "51",  "52",  "53"))
# 
# RS_PECONHENTOS_GRAF_CE_Outros <- ggplot(AUX_GRAF, aes(Ordem))  +
#   theme(axis.text.x = element_text(angle = 90, 
#                                    vjust = .5,
#                                    face = "bold",
#                                    size = 12)) +
#   labs(caption = Fonte,
#        title = "CANAL ENDÊMICO - ACIDENTES COM OUTROS ANIMAIS PEÇONHENTOS",
#        subtitle = paste0("Casos Notificados - ", RS, "ª Regional de Saúde")) +
#   theme(
#     panel.grid.major = element_line(color = "#C0C0C0"),
#     panel.grid.minor = element_blank(),
#     panel.background = element_rect(fill = "#B22222"),
#     plot.title = element_text(face = "bold",
#                               size = 24,
#                               colour = "#1C1C1C"),
#     plot.caption = element_text(hjust = 0, 
#                                 size = 12)
#   ) +
#   geom_area(aes(y = Lim_Superior),
#             fill = "#F0E68C",
#             alpha = 0.9) +
#   geom_area(aes( y = Mediana), 
#             fill = "#556B2F") +
#   geom_line(aes( y = `2025`), 
#             stat = "identity", 
#             color = "black", 
#             linewidth = 1.5) +
#   xlab("Semana Epidemiológica") +
#   ylab("Número de Casos") +
#   scale_x_continuous(breaks = c(1:53), 
#                      label = AUX_GRAF$Sem_EPI) +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.05)
#   )
#   )
