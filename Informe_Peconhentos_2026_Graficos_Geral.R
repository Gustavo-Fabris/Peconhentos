############ Criando uma função Theme para ser utilizado por todos os gráficos      ##################################################

Theme <- function(){
  theme(axis.text.x = element_text(angle = 50, 
                                   vjust = .5,
                                   face = "bold",
                                   size = 14),
        panel.grid.major = element_line(color = "#C0C0C0"),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = "#F5F5F5"),
        plot.title = element_text(face = "bold",
                                  size = 24,
                                  colour = "black"),
        legend.position = "bottom")
}

######################################################################################################################################
#################################################    Séries Históricas     ###########################################################

###################################  Notificados  ##########################################################################

AUX <- RS_Serie_Historica_Geral[-1, c(1, 5:36)]

AUX[, 1] <- as.factor(AUX[, 1])

colnames(AUX)[1] <- "Ano"

RS_PECONHENTOS_GRAF_SERIE_HIST_Geral <- ggplot(AUX, aes(x = Ano,
                                                        y = Notificados, 
                                                        group = 1)
) +
  geom_line(linewidth = 1.8,
            colour = "black") +
  geom_point(fill = "grey",
             size = 7,
             shape = 21) +
  labs(caption = Fonte, 
       y = "Número de Casos",
       x = NULL,
       title = "Série Histórica - Casos Notificados (2016 a 2025)",
       subtitle = "Notificações referentes ao município de ocorrência") +
  geom_label(aes(label = Notificados), 
             size = 6, 
             alpha = 0.5,
             vjust = -0.5)  +
  scale_y_continuous(expand = expansion(mult = c(0.5, 0.5)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0,
                                     size = 12),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

########################################    Serpentes, Escorpiões e lagartas    #######################################################

AUX <- RS_Serie_Historica_Tipo_Acid[-1, c(1, 5, 7:10)]

AUX[, 1] <- as.factor(AUX[, 1])

colnames(AUX)[1] <- "Ano"

AUX <- pivot_longer(AUX, 
                    2:6, 
                    names_to = "Animal", 
                    values_to = "Notificacoes")

RS_PECONHENTOS_GRAF_SERIE_HIST_DEMAIS <- ggplot(AUX, aes(x = Ano, 
                                                         y = Notificacoes)) +
  geom_line(aes(x = Ano,
                y = Notificacoes,
                colour = Animal,
                group = Animal),
            linewidth = 1.5) +
  geom_point(fill = "grey",
             size = 4,
             shape = 21) + 
  labs(caption = Fonte, 
       y = "Número de Casos",
       x = NULL,
       title = "Série Histórica - Demais Animais Peçonhentos (2016 a 2025)",
       subtitle = "Notificações (Abelha, Escorpião, Lagarta, Serpente, Outros) referentes ao município de ocorrência") +
  # geom_label(aes(label = Notificacoes), 
  #            size = 4, 
  #            alpha = 0.5,
  #            vjust = -0.5)  +
  scale_colour_manual(name = "Animal",
                      values = c("Lagarta" = "#6495ED", 
                                 "Serpente" = "#4F4F4F",
                                 "Abelha" = "#8B008B",
                                 "Outros" = "#FF4500",
                                 "Escorpiao" = "#008B8B")
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 18), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0,
                                     size = 12),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

########################################  Aranhas   ####################################################################

AUX <- RS_Serie_Historica_Tipo_Acid[-1, c(1, 5:11)]  

AUX[, 1] <- as.factor(AUX[, 1])

colnames(AUX)[1] <- "Ano"

RS_PECONHENTOS_GRAF_SERIE_HIST_Aranha <- ggplot(AUX, aes(x = Ano,
                                                         y = Aranha,
                                                         group = 1)) +
  geom_line(linewidth = 1.8,
            colour = "black") +
  geom_point(fill = "grey",
             size = 6,
             shape = 21) +
  labs(caption = Fonte, 
       y = "Número de Casos",
       x = NULL,
       title = "Série Histórica - Acidentes com Aranhas (2016 a 2025)",
       subtitle = "Notificações referentes ao município de ocorrência") +
  geom_label(aes(label = Aranha), 
             size = 6, 
             alpha = 0.5,
             vjust = -0.5)  +
  scale_y_continuous(expand = expansion(mult = c(0.5, 0.5))) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0,
                                     size = 12),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

# ################################################   Serpentes    ######################################################
# 
# RS_PECONHENTOS_GRAF_SERIE_HIST_Serpentes <-  ggplot(AUX, aes(x = Ano,
#                                                              y = Serpente,
#                                                              group = 1)) +
#   geom_line(linewidth = 1.8,
#             colour = "black") +
#   geom_point(fill = "grey",
#              size = 7,
#              shape = 21) +
#   labs(caption = Fonte, 
#        y = "Número de Casos",
#        x = NULL,
#        title = "SÉRIE HISTÓRICA - NOTIFICAÇÕES DE ACIDENTES COM SERPENTES (2016 a 2025)",
#        subtitle = "Notificações referentes ao município de residência") +
#   geom_label(aes(label = Serpente), 
#              size = 6, 
#              alpha = 0.5,
#              vjust = -0.5)  +
#   scale_y_continuous(expand = expansion(mult = c(0.5, 0.5)
#   )
#   ) +
#   Theme() +
#   theme(axis.text.x = element_text(angle = 0),
#         plot.caption = element_text(hjust = 0, 
#                                     size = 13),
#         plot.subtitle = element_text(size = 20)
#   )
# 

# ################################################   Escorpiões    ######################################################
# 
# RS_PECONHENTOS_GRAF_SERIE_HIST_Escorpiao <-  ggplot(AUX, aes(x = Ano,
#                                                              y = Escorpiao,
#                                                              group = 1)) +
#   geom_line(linewidth = 1.8,
#             colour = "black") +
#   geom_point(fill = "grey",
#              size = 7,
#              shape = 21) +
#   labs(caption = Fonte, 
#        y = "Número de Casos",
#        x = NULL,
#        title = "SÉRIE HISTÓRICA - NOTIFICAÇÕES DE ACIDENTES COM ESCORPIÕES (2016 a 2025)",
#        subtitle = "Notificações referentes ao município de residência") +
#   geom_label(aes(label = Escorpiao), 
#              size = 6, 
#              alpha = 0.5,
#              vjust = -0.5)  +
#   scale_y_continuous(expand = expansion(mult = c(0.5, 0.5)
#   )
#   ) +
#   Theme() +
#   theme(axis.text.x = element_text(angle = 0),
#         plot.caption = element_text(hjust = 0, 
#                                     size = 13),
#         plot.subtitle = element_text(size = 20)
#   )
# 
# #######################################   Abelhas   ############################################################################
# 
# RS_PECONHENTOS_GRAF_SERIE_HIST_Abelha <-  ggplot(AUX, aes(x = Ano,
#                                                           y = Abelha,
#                                                           group = 1)
# ) +
#   geom_line(linewidth = 1.8,
#             colour = "black") +
#   geom_point(fill = "grey",
#              size = 7,
#              shape = 21) +
#   labs(caption = Fonte, 
#        y = "Número de Casos",
#        x = NULL,
#        title = "SÉRIE HISTÓRICA - NOTIFICAÇÕES DE ACIDENTES COM ABELHAS (2016 a 2025)",
#        subtitle = "Notificações referentes ao município de residência") +
#   geom_label(aes(label = Abelha), 
#              size = 6, 
#              alpha = 0.5,
#              vjust = -0.5)  +
#   scale_y_continuous(expand = expansion(mult = c(0.5, 0.5)
#   )
#   ) +
#   Theme() +
#   theme(axis.text.x = element_text(angle = 0),
#         plot.caption = element_text(hjust = 0, 
#                                     size = 13),
#         plot.subtitle = element_text(size = 20)
#   )
# 
# ##################################   Lagarta  ####################################################################
# 
# RS_PECONHENTOS_GRAF_SERIE_HIST_Lagarta <-  ggplot(AUX, aes(x = Ano,
#                                                            y = Lagarta,
#                                                            group = 1)) +
#   geom_line(linewidth = 1.8,
#             colour = "black") +
#   geom_point(fill = "grey",
#              size = 7,
#              shape = 21) +
#   labs(caption = Fonte, 
#        y = "Número de Casos",
#        x = NULL,
#        title = "SÉRIE HISTÓRICA - NOTIFICAÇÕES DE ACIDENTES COM LAGARTAS (2016 a 2025)",
#        subtitle = "Notificações referentes ao município de residência") +
#   geom_label(aes(label = Lagarta), 
#              size = 6, 
#              alpha = 0.5,
#              vjust = -0.5)  +
#   scale_y_continuous(expand = expansion(mult = c(0.5, 0.5)
#   )
#   ) +
#   Theme() +
#   theme(axis.text.x = element_text(angle = 0),
#         plot.caption = element_text(hjust = 0, 
#                                     size = 13),
#         plot.subtitle = element_text(size = 20)
#   )
# 
# ####################################   Outros    #################################################################
# 
# RS_PECONHENTOS_GRAF_SERIE_HIST_Outros <- ggplot(AUX, aes(x = Ano,
#                                                          y = Outros,
#                                                          group = 1)
# ) +
#   geom_line(linewidth = 1.8,
#             colour = "black") +
#   geom_point(fill = "grey",
#              size = 7,
#              shape = 21) +
#   labs(caption = Fonte, 
#        y = "Número de Casos",
#        x = NULL,
#        title = "SÉRIE HISTÓRICA - NOTIFICAÇÕES DE ACIDENTES COM OUTROS ANIMAIS PEÇONHENTOS (2016 a 2025)",
#        subtitle = "Notificações referentes ao município de residência") +
#   geom_label(aes(label = Outros), 
#              size = 4, 
#              alpha = 0.5,
#              vjust = -0.5)  +
#   scale_y_continuous(expand = expansion(mult = c(0.5, 0.5)
#   )
#   ) +
#   Theme() +
#   theme(axis.text.x = element_text(angle = 0),
#         plot.caption = element_text(hjust = 0, 
#                                     size = 13),
#         plot.subtitle = element_text(size = 20)
#   )

###################################################################################################################################
########################################### Gráfico de Incidência  ################################################################

AUX <- RS_PECONHENTOS_2022_Incidencia[-nrow(RS_PECONHENTOS_2022_Incidencia), c(1, 3)]

AUX <- RS_PECONHENTOS_2022_Incidencia %>%
  mutate(Incidencia2022 = (apply(RS_PECONHENTOS_2022_Incidencia[, 5:11], 1, sum)/Populacao) * 100000)

AUX_GRAF <- AUX[, c(2, 4, 12)]

AUX_GRAF$Incidencia2022 <- format(round(AUX_GRAF$Incidencia2022, 2)
)

AUX <- RS_PECONHENTOS_2023_Incidencia[-nrow(RS_PECONHENTOS_2023_Incidencia), c(1, 3)]

AUX <- RS_PECONHENTOS_2023_Incidencia %>%
  mutate(Incidencia2023 = (apply(RS_PECONHENTOS_2023_Incidencia[, 5:11], 1, sum)/Populacao) * 100000)

AUX_GRAF[, 4] <- AUX[, c(12)]

colnames(AUX_GRAF)[4] <- "Incidencia2023"

AUX_GRAF$Incidencia2023 <- format(round(AUX_GRAF$Incidencia2023, 2)
)

AUX <- RS_PECONHENTOS_2024_Incidencia[-nrow(RS_PECONHENTOS_2024_Incidencia), c(1, 3)]

AUX <- RS_PECONHENTOS_2024_Incidencia %>%
  mutate(Incidencia2024 = (apply(RS_PECONHENTOS_2024_Incidencia[, 5:11], 1, sum)/Populacao) * 100000)

AUX_GRAF[, 5] <- AUX[, c(12)]

colnames(AUX_GRAF)[5] <- "Incidencia2024"

AUX_GRAF$Incidencia2024 <- format(round(AUX_GRAF$Incidencia2024, 2)
)

AUX <- RS_PECONHENTOS_2025_Incidencia[-nrow(RS_PECONHENTOS_2025_Incidencia), c(1, 3)]

AUX <- RS_PECONHENTOS_2025_Incidencia %>%
  mutate(Incidencia2025 = (apply(RS_PECONHENTOS_2025_Incidencia[, 5:11], 1, sum)/Populacao) * 100000)

AUX_GRAF[, 6] <- AUX[, c(12)]

colnames(AUX_GRAF)[6] <- "Incidencia2025"

AUX_GRAF$Incidencia2025 <- format(round(AUX_GRAF$Incidencia2025, 2)
)

AUX_GRAF <- AUX_GRAF[-nrow(AUX_GRAF),]

RS_PECONHENTOS_GRAF_Incidencia_01 <- ggplot(AUX_GRAF[c(1:8),], 
                                            aes(x = Município)
) +
  labs(caption = Fonte, 
       y = "Incidência",
       x = NULL,
       title = "Incidência por Município (Ocorrência) na 22ª RS",
       subtitle = "Casos por 100.000 habitantes") +
  geom_bar(aes(y = Incidencia2022,
               fill = "Incidencia2022"),
           stat = "identity",
           color = "black",
           linewidth = 0.8,
           width = .2,
           position = position_nudge(x = -.30)
  ) +
  geom_label(aes(y = Incidencia2022,
                 label = Incidencia2022), 
             size = 2.7, 
             alpha = 0.5,
             vjust = 0.1,
             nudge_x = -.30,
  )   +
  geom_bar(aes(y = Incidencia2023,
               fill = "Incidencia2023"),
           stat = "identity",
           color = "black",
           linewidth = 0.8,
           width = .2,
           position = position_nudge(x = -.10)
  ) +
  geom_label(aes(y = Incidencia2023,
                 label = Incidencia2023), 
             size = 2.7, 
             alpha = 0.5,
             vjust = 0.1,
             nudge_x = -.10)  +
  geom_bar(aes(y = Incidencia2024,
               fill = "Incidencia2024"),
           stat = "identity",
           color = "black",
           linewidth = 0.8,
           width = .2,
           position = position_nudge(x = .10)
  ) +
  geom_label(aes(y = Incidencia2024,
                 label = Incidencia2024), 
             size = 3, 
             alpha = 0.5,
             vjust = 0.1,
             nudge_x = .10)  +
  geom_bar(aes(y = Incidencia2025,
               fill = "Incidencia2025"),
           stat = "identity",
           color = "black",
           linewidth = 0.8,
           width = .2,
           position = position_nudge(x = .30)
  ) +
  geom_label(aes(y = Incidencia2025,
                 label = Incidencia2025), 
             size = 3, 
             alpha = 0.5,
             vjust = 0.1,
             nudge_x = .30) +
  scale_fill_manual(name = "",
                    values = c("Incidencia2022" = "#6495ED", 
                               "Incidencia2023" = "#5F9EA0",
                               "Incidencia2024" = "#008B8B",
                               "Incidencia2025" = "#8FBC8F")
  ) +
  scale_y_discrete(expand = expansion(mult = c(0, 0.05)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 25),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0,
                                     size = 12),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

####################################################################################################

RS_PECONHENTOS_GRAF_Incidencia_02 <- ggplot(AUX_GRAF[c(9:16),], aes(x = Município)) +
  labs(caption = Fonte, 
       y = "Incidência",
       x = NULL,
       title = "Incidência por Município (Ocorrência) na 22ª RS",
       subtitle = "Casos por 100.000 habitantes") +
  geom_bar(aes(y = Incidencia2022,
               fill = "Incidencia2022"),
           stat = "identity",
           color = "black",
           linewidth = 0.8,
           width = .2,
           position = position_nudge(x = -.30)) +
  geom_label(aes(y = Incidencia2022,
                 label = Incidencia2022), 
             size = 3, 
             alpha = 0.5,
             vjust = 0.1,
             nudge_x = -.30)  +
  geom_bar(aes(y = Incidencia2023,
               fill = "Incidencia2023"),
           stat = "identity",
           color = "black",
           linewidth = 0.8,
           width = .2,
           position = position_nudge(x = -.10)) +
  geom_label(aes(y = Incidencia2023,
                 label = Incidencia2023), 
             size = 3, 
             alpha = 0.5,
             vjust = 0.1,
             nudge_x = -.10)  +
  geom_bar(aes(y = Incidencia2024,
               fill = "Incidencia2024"),
           stat = "identity",
           color = "black",
           linewidth = 0.8,
           width = .2,
           position = position_nudge(x = .10)) +
  geom_label(aes(y = Incidencia2024,
                 label = Incidencia2024), 
             size = 3, 
             alpha = 0.5,
             vjust = 0.1,
             nudge_x = .10)  +
  geom_bar(aes(y = Incidencia2025,
               fill = "Incidencia2025"),
           stat = "identity",
           color = "black",
           linewidth = 0.8,
           width = .2,
           position = position_nudge(x = .30)) +
  geom_label(aes(y = Incidencia2025,
                 label = Incidencia2025), 
             size = 3, 
             alpha = 0.5,
             vjust = 0.1,
             nudge_x = .30) +
  scale_fill_manual(name = "",
                    values = c("Incidencia2022" = "#6495ED", 
                               "Incidencia2023" = "#5F9EA0",
                               "Incidencia2024" = "#008B8B",
                               "Incidencia2025" = "#8FBC8F")) +
  scale_y_discrete(expand = expansion(mult = c(0, 0.05))) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 25),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0,
                                     size = 12),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

#######################################   Zona Ocorrência  ##################################################################
##################################### Gráfico total  ########################################################################

AUX <- RS_Serie_Historica_Geral[-c(1, nrow(RS_Serie_Historica_Geral)), c(1, 6:9)]

AUX <- apply(AUX[, -1], 2, sum)

AUX <- as.data.frame(AUX)

AUX[, 2] <- c("Urbana", "Rural", "Periurbana", "Ignorados")

colnames(AUX) <- c("Casos", "Zona")

RS_PECONHENTOS_GRAF_ZONA_REGIONAL_Historico <- ggplot(AUX, aes(x = Zona,
                                                               y = Casos)) +
  geom_bar(stat = "identity",
           color = "black",
           fill = "#E6E6FA",
           linewidth = 0.8) +
  labs(caption = Fonte, 
       y = "Número de Casos",
       x = "Zona de Ocorrência",
       title = "Zona de Ocorrência dos Acidentes Notificados (2016 - 2024)",
       subtitle = "Casos notificados no território da 22ª Regional de Saúde") +
  geom_label(aes(label = Casos), 
             size = 5, 
             alpha = 0.5,
             vjust = 0.1)  +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0,
                                     size = 12),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

######################## Zona de Ocorrência Gráfico 2025  #############################################################

AUX <- RS_Serie_Historica_Geral[nrow(RS_Serie_Historica_Geral), 6:9]

AUX <- as.data.frame(t(AUX))

AUX[,2] <- c("Urbana", "Rural", "Periurbana", "Ignorado")

colnames(AUX) <- c("Casos", "Zona")

RS_PECONHENTOS_GRAF_ZONA_REGIONAL <- ggplot(AUX, aes(x = Zona, 
                                                     y = Casos)
) +
  geom_bar(stat = "identity",
           color = "black",
           fill = "#008B8B",
           linewidth = 0.8) +
  labs(caption = Fonte, 
       y = "Número de Casos",
       x = "Zona de Ocorrência",
       title = "Zona de Ocorrência dos Acidentes Notificados - 2025",
       subtitle = "Casos notificados no território da 22ª Regional de Saúde") +
  geom_label(aes(label = Casos), 
             size = 5, 
             alpha = 0.5,
             vjust = 0.1)  +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0,
                                     size = 12),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

# #######################     Gráfico Sexo histórico    ########################################################
# 
# AUX <- RS_Serie_Historica_Geral[-c(1, nrow(RS_Serie_Historica_Geral)), c(1, 10:11)]
# 
# AUX <- apply(AUX[, -1], 2, sum)
# 
# AUX <- as.data.frame(AUX)
# 
# AUX[,2] <- c("Feminino", "Masculino")
# 
# colnames(AUX) <- c("Casos", "Sexo")
# 
# RS_PECONHENTOS_GRAF_SEXO_HIST <- ggplot(AUX, 
#                                         aes(x = Sexo, 
#                                             y = Casos)
# ) +
#   geom_bar(stat = "identity",
#            color = "black",
#            fill = "#DDA0DD",
#            linewidth = 0.8,
#            width = 0.4) +
#   labs(caption = Fonte, 
#        y = "Número de Casos",
#        x = "Sexo",
#        title = "Sexo dos Acidentes Notificados (2016 - 2024)",
#        subtitle = "Casos notificados no território da 22ª Regional de Saúde") +
#   geom_label(aes(label = Casos), 
#              size = 5, 
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
#   Theme() +
#   theme(axis.text.x = element_text(angle = 0),
#         plot.caption = element_text(hjust = 0))

################################### SEXO 2025 ###########################################################################

AUX <- RS_Serie_Historica_Geral[nrow(RS_Serie_Historica_Geral), 10:11]

AUX <- as.data.frame(t(AUX))

AUX[,2] <- c("Feminino", "Masculino")

colnames(AUX) <- c("Casos", "Sexo")

RS_PECONHENTOS_GRAF_SEXO <- ggplot(AUX, aes(x = Sexo, 
                                            y = Casos)
) +
  geom_bar(stat = "identity",
           color = "black",
           fill = "#556B2F",
           linewidth = 0.8,
           width = 0.4) +
  labs(caption = Fonte, 
       y = "Número de Casos",
       x = "Sexo",
       title = "Sexo dos Acidentes Notificados - 2025",
       subtitle = "Casos notificados no território da 22ª Regional de Saúde") +
  geom_label(aes(label = Casos), 
             size = 5, 
             alpha = 0.5,
             vjust = 0.1)  +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0,
                                     size = 12),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

####################################    Pirâmide Etária   ###########################################################

AUX <- c("< 01", "< 01", "01 - 04", "01 - 04", "05 - 09", "05 - 09", "10 - 14", "10 - 14", "15 - 19", "15 - 19", "20 - 24", "20 - 24", 
         "25 - 29", "25 - 29", "30 - 34", "30 - 34", "35 - 39", "35 - 39", "40 - 44", "40 - 44", "45 - 49", "45 - 49", "50 - 54", "50 - 54",
         "55 - 59", "55 - 59", "60 - 64", "60 - 64", "65 - 69", "65 - 69", "70 - 74",  "70 - 74", "75 - 79", "75 - 79", "80 - 84", 
         "80 - 84", "> 84", "> 84")

AUX <- as.data.frame(AUX)

AUX[, 2] <- c("M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", 
              "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F")

AUX[1, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N <= 4000 & CS_SEXO == "M") %>%
  count()

AUX[2, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N <= 4000 & CS_SEXO == "F") %>%
  count()

AUX[3, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4000 & NU_IDADE_N <= 4004 & CS_SEXO == "M") %>%
  count()

AUX[4, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4000 & NU_IDADE_N <= 4004 & CS_SEXO == "F") %>%
  count()

AUX[5, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4004 & NU_IDADE_N <= 4009 & CS_SEXO == "M") %>%
  count()

AUX[6, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4004 & NU_IDADE_N <= 4009 & CS_SEXO == "F") %>%
  count()

AUX[7, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4009 & NU_IDADE_N <= 4014 & CS_SEXO == "M") %>%
  count()

AUX[8, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4009 & NU_IDADE_N <= 4014 & CS_SEXO == "F") %>%
  count()

AUX[9, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4014 & NU_IDADE_N <= 4019 & CS_SEXO == "M") %>%
  count()

AUX[10, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4014 & NU_IDADE_N <= 4019 & CS_SEXO == "F") %>%
  count()

AUX[11, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4019 & NU_IDADE_N <= 4024 & CS_SEXO == "M") %>%
  count()

AUX[12, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4019 & NU_IDADE_N <= 4024 & CS_SEXO == "F") %>%
  count()

AUX[13, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4024 & NU_IDADE_N <= 4029 & CS_SEXO == "M") %>%
  count()

AUX[14, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4024 & NU_IDADE_N <= 4029 & CS_SEXO == "F") %>%
  count()

AUX[15, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4029 & NU_IDADE_N <= 4034 & CS_SEXO == "M") %>%
  count()

AUX[16, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4029 & NU_IDADE_N <= 4034 & CS_SEXO == "F") %>%
  count()

AUX[17, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4034 & NU_IDADE_N <= 4039 & CS_SEXO == "M") %>%
  count()

AUX[18, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4034 & NU_IDADE_N <= 4039 & CS_SEXO == "F") %>%
  count()

AUX[19, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4039 & NU_IDADE_N <= 4044 & CS_SEXO == "M") %>%
  count()

AUX[20, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4039 & NU_IDADE_N <= 4044 & CS_SEXO == "F") %>%
  count()

AUX[21, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4044 & NU_IDADE_N <= 4049 & CS_SEXO == "M") %>%
  count()

AUX[22, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4044 & NU_IDADE_N <= 4049 & CS_SEXO == "F") %>%
  count()

AUX[23, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4049 & NU_IDADE_N <= 4054 & CS_SEXO == "M") %>%
  count()

AUX[24, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4049 & NU_IDADE_N <= 4054 & CS_SEXO == "F") %>%
  count()

AUX[25, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4054 & NU_IDADE_N <= 4059 & CS_SEXO == "M") %>%
  count()

AUX[26, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4054 & NU_IDADE_N <= 4059 & CS_SEXO == "F") %>%
  count()

AUX[27, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4059 & NU_IDADE_N <= 4064 & CS_SEXO == "M") %>%
  count()

AUX[28, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4059 & NU_IDADE_N <= 4064 & CS_SEXO == "F") %>%
  count()

AUX[29, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4064 & NU_IDADE_N <= 4069 & CS_SEXO == "M") %>%
  count()

AUX[30, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4064 & NU_IDADE_N <= 4069 & CS_SEXO == "F") %>%
  count()

AUX[31, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4069 & NU_IDADE_N <= 4074 & CS_SEXO == "M") %>%
  count()

AUX[32, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4069 & NU_IDADE_N <= 4074 & CS_SEXO == "F") %>%
  count()

AUX[33, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4074 & NU_IDADE_N <= 4079 & CS_SEXO == "M") %>%
  count()

AUX[34, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4074 & NU_IDADE_N <= 4079 & CS_SEXO == "F") %>%
  count()

AUX[35, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4079 & NU_IDADE_N <= 4084 & CS_SEXO == "M") %>%
  count()

AUX[36, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4079 & NU_IDADE_N <= 4084 & CS_SEXO == "F") %>%
  count()

AUX[37, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4084 & CS_SEXO == "M") %>%
  count()

AUX[38, 3] <- SINAN_PECONHENTOS_2025[, 17:18] %>%
  filter(NU_IDADE_N > 4084 & CS_SEXO == "F") %>%
  count()

colnames(AUX) <- c("Grupo_Idade", "Sexo", "Populacao")

AUX <- AUX %>%
  mutate(Pop = case_when(Sexo == "M" ~ Populacao * -1,
                         Sexo == "F" ~ Populacao ))

AUX <- AUX %>% 
  mutate(Sexo_Legenda = case_when(Sexo == "M" ~ "Masculino",
                                  Sexo == "F" ~ "Feminino"))

AUX <- AUX %>%
  mutate(grupo_Idade_FACT = factor(Grupo_Idade, 
                                   levels = c(
                                     "< 01",
                                     "01 - 04",
                                     "05 - 09",
                                     "10 - 14",
                                     "15 - 19",
                                     "20 - 24",
                                     "25 - 29",
                                     "30 - 34",
                                     "35 - 39",
                                     "40 - 44",
                                     "45 - 49",
                                     "50 - 54",
                                     "55 - 59",
                                     "60 - 64",
                                     "65 - 69",
                                     "70 - 74",
                                     "75 - 79",
                                     "80 - 84",
                                     "> 84")
  )
  )

RS_PECONHENTOS_GRAF_PIRAMIDE <- ggplot(AUX, 
                                       aes(x = Pop,
                                           y = grupo_Idade_FACT, 
                                           fill = Sexo_Legenda)) +
  geom_col(color = "black",
           linewidth = 0.8) +
  labs(title = "Pirâmide Etária 22ª RS (2025)",
       y = "Faixa Etária",
       x = "Nº de Notificações",
       fill = "Sexo",
       caption = Fonte) +
  scale_x_continuous(labels = abs) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0,
                                     size = 12),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

####################  Pirâmide Etária Série Histórica  ########################
AUX <- c("< 01", "< 01", "01 - 04", "01 - 04", "05 - 09", "05 - 09", "10 - 14", "10 - 14", "15 - 19", "15 - 19", "20 - 24", "20 - 24", 
         "25 - 29", "25 - 29", "30 - 34", "30 - 34", "35 - 39", "35 - 39", "40 - 44", "40 - 44", "45 - 49", "45 - 49", "50 - 54", "50 - 54",
         "55 - 59", "55 - 59", "60 - 64", "60 - 64", "65 - 69", "65 - 69", "70 - 74",  "70 - 74", "75 - 79", "75 - 79", "80 - 84", 
         "80 - 84", "> 84", "> 84")

AUX <- as.data.frame(AUX)

AUX[, 2] <- c("M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", 
              "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F", "M", "F")

AUX[1, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N <= 4000 & CS_SEXO == "M") %>%
  count()

AUX[2, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N <= 4000 & CS_SEXO == "F") %>%
  count()

AUX[3, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4000 & NU_IDADE_N <= 4004 & CS_SEXO == "M") %>%
  count()

AUX[4, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4000 & NU_IDADE_N <= 4004 & CS_SEXO == "F") %>%
  count()

AUX[5, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4004 & NU_IDADE_N <= 4009 & CS_SEXO == "M") %>%
  count()

AUX[6, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4004 & NU_IDADE_N <= 4009 & CS_SEXO == "F") %>%
  count()

AUX[7, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4009 & NU_IDADE_N <= 4014 & CS_SEXO == "M") %>%
  count()

AUX[8, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4009 & NU_IDADE_N <= 4014 & CS_SEXO == "F") %>%
  count()

AUX[9, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4014 & NU_IDADE_N <= 4019 & CS_SEXO == "M") %>%
  count()

AUX[10, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4014 & NU_IDADE_N <= 4019 & CS_SEXO == "F") %>%
  count()

AUX[11, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4019 & NU_IDADE_N <= 4024 & CS_SEXO == "M") %>%
  count()

AUX[12, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4019 & NU_IDADE_N <= 4024 & CS_SEXO == "F") %>%
  count()

AUX[13, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4024 & NU_IDADE_N <= 4029 & CS_SEXO == "M") %>%
  count()

AUX[14, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4024 & NU_IDADE_N <= 4029 & CS_SEXO == "F") %>%
  count()

AUX[15, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4029 & NU_IDADE_N <= 4034 & CS_SEXO == "M") %>%
  count()

AUX[16, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4029 & NU_IDADE_N <= 4034 & CS_SEXO == "F") %>%
  count()

AUX[17, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4034 & NU_IDADE_N <= 4039 & CS_SEXO == "M") %>%
  count()

AUX[18, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4034 & NU_IDADE_N <= 4039 & CS_SEXO == "F") %>%
  count()

AUX[19, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4039 & NU_IDADE_N <= 4044 & CS_SEXO == "M") %>%
  count()

AUX[20, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4039 & NU_IDADE_N <= 4044 & CS_SEXO == "F") %>%
  count()

AUX[21, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4044 & NU_IDADE_N <= 4049 & CS_SEXO == "M") %>%
  count()

AUX[22, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4044 & NU_IDADE_N <= 4049 & CS_SEXO == "F") %>%
  count()

AUX[23, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4049 & NU_IDADE_N <= 4054 & CS_SEXO == "M") %>%
  count()

AUX[24, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4049 & NU_IDADE_N <= 4054 & CS_SEXO == "F") %>%
  count()

AUX[25, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4054 & NU_IDADE_N <= 4059 & CS_SEXO == "M") %>%
  count()

AUX[26, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4054 & NU_IDADE_N <= 4059 & CS_SEXO == "F") %>%
  count()

AUX[27, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4059 & NU_IDADE_N <= 4064 & CS_SEXO == "M") %>%
  count()

AUX[28, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4059 & NU_IDADE_N <= 4064 & CS_SEXO == "F") %>%
  count()

AUX[29, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4064 & NU_IDADE_N <= 4069 & CS_SEXO == "M") %>%
  count()

AUX[30, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4064 & NU_IDADE_N <= 4069 & CS_SEXO == "F") %>%
  count()

AUX[31, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4069 & NU_IDADE_N <= 4074 & CS_SEXO == "M") %>%
  count()

AUX[32, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4069 & NU_IDADE_N <= 4074 & CS_SEXO == "F") %>%
  count()

AUX[33, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4074 & NU_IDADE_N <= 4079 & CS_SEXO == "M") %>%
  count()

AUX[34, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4074 & NU_IDADE_N <= 4079 & CS_SEXO == "F") %>%
  count()

AUX[35, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4079 & NU_IDADE_N <= 4084 & CS_SEXO == "M") %>%
  count()

AUX[36, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4079 & NU_IDADE_N <= 4084 & CS_SEXO == "F") %>%
  count()

AUX[37, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4084 & CS_SEXO == "M") %>%
  count()

AUX[38, 3] <- RS_SINAN_Piramide %>%
  filter(NU_IDADE_N > 4084 & CS_SEXO == "F") %>%
  count()

colnames(AUX) <- c("Grupo_Idade", "Sexo", "Populacao")

AUX <- AUX %>%
  mutate(Pop = case_when(Sexo == "M" ~ Populacao * -1,
                         Sexo == "F" ~ Populacao ))

AUX <- AUX %>% 
  mutate(Sexo_Legenda = case_when(Sexo == "M" ~ "Masculino",
                                  Sexo == "F" ~ "Feminino"))

AUX <- AUX %>%
  mutate(grupo_Idade_FACT = factor(Grupo_Idade, 
                                   levels = c(
                                     "< 01",
                                     "01 - 04",
                                     "05 - 09",
                                     "10 - 14",
                                     "15 - 19",
                                     "20 - 24",
                                     "25 - 29",
                                     "30 - 34",
                                     "35 - 39",
                                     "40 - 44",
                                     "45 - 49",
                                     "50 - 54",
                                     "55 - 59",
                                     "60 - 64",
                                     "65 - 69",
                                     "70 - 74",
                                     "75 - 79",
                                     "80 - 84",
                                     "> 84")
  )
  )

RS_PECONHENTOS_GRAF_PIRAMIDE_HIST <- ggplot(AUX, 
                                            aes(x = Pop,
                                                y = grupo_Idade_FACT, 
                                                fill = Sexo_Legenda)) +
  geom_col(color = "black",
           linewidth = 0.8) +
  labs(title = "Pirâmide Etária 22ª RS (2016 - 2024)",
       y = "Faixa Etária",
       x = "Nº de Notificações",
       fill = "Sexo",
       caption = Fonte) +
  scale_x_continuous(labels = abs) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )
##########################################  Escolaridade  Histórico   ###############################################

AUX <- RS_Serie_Historica_Geral[-c(1, nrow(RS_Serie_Historica_Geral)), c(1, 18:26)]

AUX[nrow(AUX) +1, -1] <- apply(AUX[, -1], 2, sum)

AUX <- t(AUX[nrow(AUX),])

AUX <- as.data.frame(AUX[-1,])

AUX[, 2] <- as.factor(c("Analf.", "Fund. Incomp.", 
                        "Fundamental", "Médio Incomp.", 
                        "Médio", "Sup. Incomp.", "Superior",
                        "Não se Aplica", "Ignorado"))

AUX[, 3] <- as.factor(c(1:9))

colnames(AUX) <- c("Casos", "Escolaridade", "Ordem")

AUX[, 1] <- as.numeric(AUX[, 1])

RS_PECONHENTOS_GRAF_SERIE_HIST_Escolaridade <- ggplot(AUX) +
  geom_bar(aes(x =  Ordem, 
               y = Casos),
           stat = "identity",
           color = "black",
           fill = "#3CB371",
           linewidth = 0.8) +
  labs(title = "Notificações por Escolaridade (2016 - 2024)",
       y = "Casos",
       x = NULL,
       caption = Fonte) + 
  geom_label(aes(label = Casos, 
                 x =  Ordem, 
                 y = Casos),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_x_discrete(labels = AUX$Escolaridade) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

#############################    Escolaridade Ano corrente  ####################################################

AUX <- RS_Serie_Historica_Geral[nrow(RS_Serie_Historica_Geral), c(1, 18:26)]

AUX <- t(AUX)

AUX <- as.data.frame(AUX[-1,])

AUX[, 2] <- as.factor(c("Analf.", "Fund. Incomp.", 
                        "Fundamental", "Médio Incomp.", 
                        "Médio", "Sup. Incomp.", "Superior",
                        "Não se Aplica", "Ignorado"))

AUX[, 3] <- as.factor(c(1:9)
)

colnames(AUX) <- c("Casos", "Escolaridade", "Ordem")

AUX[, 1] <- as.numeric(AUX[, 1])

RS_PECONHENTOS_GRAF_Escolaridade <- ggplot(AUX) +
  geom_bar(aes(x =  Ordem, 
               y = Casos),
           stat = "identity",
           color = "black",
           fill = "#98FB98",
           linewidth = 0.8) +
  labs(title = "Notificações por Escolaridade (2025)",
       y = "Casos",
       x = NULL,
       caption = Fonte) + 
  geom_label(aes(label = Casos, 
                 x =  Ordem, 
                 y = Casos),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_x_discrete(labels = AUX$Escolaridade) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

################      Tipo de Acidente   ################################################################################

AUX <- RS22_PECONHENTOS_2025_TIPO_ACID[nrow(RS22_PECONHENTOS_2025_TIPO_ACID), -c(1, 2, 3, 4)]

AUX <- as.data.frame(t(AUX))

AUX[, 2] <- c("Serpente", "Aranha", "Escorpião", "Lagarta", "Abelha", "Outros", "Ignorado")

colnames(AUX) <- c("Casos", "Animal")

RS_PECONHENTOS_GRAF_TIPO_ACID <- ggplot(AUX, 
                                        aes(x = Animal)
) +
  geom_bar(aes(y = Casos),
           stat = "identity",
           color = "black",
           fill = "#66CDAA",
           linewidth = 0.8) +
  labs(title = "Acidentes com Animais Peçonhentos na 22ª RS (2025)",
       y = "Casos",
       x = NULL,
       caption = Fonte) + 
  geom_label(aes(label = Casos, 
                 x =  Animal, 
                 y = Casos),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

################      Tipo de Acidente   ################################################################################

AUX <- RS_Serie_Historica_Tipo_Acid[-c(1, nrow(RS_Serie_Historica_Tipo_Acid)), -c(2, 3, 4)]

AUX <- as.data.frame(apply(AUX[, -1], 2, sum))

AUX[, 2] <- c("Serpente", "Aranha", "Escorpião", "Lagarta", "Abelha", "Outros", "Ignorado")

colnames(AUX) <- c("Casos", "Animal")

RS_PECONHENTOS_GRAF_TIPO_ACID_HIST <- ggplot(AUX, 
                                             aes(x = Animal)
) +
  geom_bar(aes(y = Casos),
           stat = "identity",
           color = "black",
           fill = "#9ACD32",
           linewidth = 0.8) +
  labs(title = "Acidentes com Animais Peçonhentos na 22ª RS (2016 -2024)",
       y = "Casos",
       x = NULL,
       caption = Fonte) + 
  geom_label(aes(label = Casos, 
                 x =  Animal, 
                 y = Casos),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

# ################      Serpentes por município   ################################################################################
# 
# AUX <- RS22_PECONHENTOS_2025_TIPO_ACID[-nrow(RS22_PECONHENTOS_2025_TIPO_ACID),]
# 
# RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Serpente <- ggplot(AUX, 
#                                                             aes(x = Município)
# ) +
#   geom_bar(aes(y = Serpente),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Acidentes com Serpentes/Município - 2025",
#        subtitle = "Município de residência",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Serpente, 
#                  x =  Município, 
#                  y = Serpente),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
# ###########################    Aranha por município    ###########################################3
# 
# AUX <- RS22_PECONHENTOS_2025_TIPO_ACID[-nrow(RS22_PECONHENTOS_2025_TIPO_ACID),]
# 
# RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Aranha <- ggplot(AUX, 
#                                                           aes(x = Município)
# ) +
#   geom_bar(aes(y = Aranha),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Acidentes com Aranhas/Município - 2025",
#        subtitle = "Município de residência",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Aranha, 
#                  x =  Município, 
#                  y = Aranha),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
# ##############Abelhas por município
# 
# AUX <- RS22_PECONHENTOS_2025_TIPO_ACID[-nrow(RS22_PECONHENTOS_2025_TIPO_ACID),]
# 
# RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Abelha <- ggplot(AUX, 
#                                                           aes(x = Município)
# ) +
#   geom_bar(aes(y = Abelha),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Acidentes com Abelhas/Município - 2025",
#        subtitle = "Município de residência",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Abelha, 
#                  x =  Município, 
#                  y = Abelha),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
# #########################################################  Escorpião por município
# 
# AUX <- RS22_PECONHENTOS_2025_TIPO_ACID[-nrow(RS22_PECONHENTOS_2025_TIPO_ACID),]
# 
# RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Escorpiao <- ggplot(AUX, 
#                                                              aes(x = Município)
# ) +
#   geom_bar(aes(y = Escorpiao),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Acidentes com Escorpiões/Município - 2025",
#        subtitle = "Município de residência",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Escorpiao, 
#                  x =  Município, 
#                  y = Escorpiao),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
# ###############################################  Lagarta por município
# 
# AUX <- RS22_PECONHENTOS_2025_TIPO_ACID[-nrow(RS22_PECONHENTOS_2025_TIPO_ACID),]
# 
# RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Lagarta <- ggplot(AUX, 
#                                                            aes(x = Município)
# ) +
#   geom_bar(aes(y = Lagarta),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Acidentes com Lagartas/Município - 2025",
#        subtitle = "Município de residência",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Lagarta, 
#                  x =  Município, 
#                  y = Lagarta),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
# ############################################################  Outros por município
# 
# AUX <- RS22_PECONHENTOS_2025_TIPO_ACID[-nrow(RS22_PECONHENTOS_2025_TIPO_ACID),]
# 
# RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Outros <- ggplot(AUX, 
#                                                           aes(x = Município)
# ) +
#   geom_bar(aes(y = Outros),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Acidentes com Outros Animais/Município - 2025",
#        subtitle = "Município de residência",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Outros, 
#                  x =  Município, 
#                  y = Outros),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
##################################################  Local da picada  2025

AUX <- RS22_PECONHENTOS_2025_LOCAL_PICADA[nrow(RS22_PECONHENTOS_2025_LOCAL_PICADA), - c(1:4)]

AUX <- t(AUX)

AUX <- as.data.frame(AUX)

AUX[, 2] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
              "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")

colnames(AUX) <- c("Casos", "Locais")

RS_PECONHENTOS_GRAF_LOCAL_PICADA_regional <- ggplot(AUX) +
  geom_bar(aes(x = Locais,
               y = Casos),
           stat = "identity",
           color = "black",
           fill = "#DEB887",
           linewidth = 0.8) +
  labs(title = "Local da Picada (2025)",
       y = "Casos",
       x = NULL,
       caption = Fonte) + 
  geom_label(aes(label = Casos,
                 x = Locais,
                 y = Casos),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

# ######################################################  Local da picada Serpente
# 
# AUX <- RS_Serie_Histórica_Local_da_Picada_Serpente[nrow(RS_Serie_Histórica_Local_da_Picada_Serpente), -c(1, 2, 3, 4)]
# 
# AUX <- as.data.frame(t(AUX))
# 
# AUX[, 2] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
#               "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")
# 
# colnames(AUX) <- c("Casos", "Locais")
# 
# RS_PECONHENTOS_GRAF_LOCAL_PICADA_Serpente_regional <- ggplot(AUX) +
#   geom_bar(aes(x = Locais,
#                y = Casos),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Local da Picada - Acidentes com Serpentes (2025)",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Casos,
#                  x = Locais,
#                  y = Casos),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
# ################  Local da picada Aranha
# 
# AUX <- RS_Serie_Histórica_Local_da_Picada_Aranha[nrow(RS_Serie_Histórica_Local_da_Picada_Aranha), -c(1, 2, 3, 4)]
# 
# AUX <- as.data.frame(t(AUX))
# 
# AUX[, 2] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
#               "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")
# 
# colnames(AUX) <- c("Casos", "Locais")
# 
# RS_PECONHENTOS_GRAF_LOCAL_PICADA_Aranha_regional <- ggplot(AUX) +
#   geom_bar(aes(x = Locais,
#                y = Casos),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Local da Picada - Acidentes com Aranhas (2025)",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Casos,
#                  x = Locais,
#                  y = Casos),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
# ################  Local da picada Escorpiões
# 
# AUX <- RS_Serie_Histórica_Local_da_Picada_Escorpiao[nrow(RS_Serie_Histórica_Local_da_Picada_Escorpiao), -c(1, 2, 3, 4)]
# 
# AUX <- as.data.frame(t(AUX))
# 
# AUX[, 2] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
#               "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")
# 
# colnames(AUX) <- c("Casos", "Locais")
# 
# RS_PECONHENTOS_GRAF_LOCAL_PICADA_Escorpiao_regional <- ggplot(AUX) +
#   geom_bar(aes(x = Locais,
#                y = Casos),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Local da Picada - Acidentes com Escorpiões (2025)",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Casos,
#                  x = Locais,
#                  y = Casos),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
# ################  Local da picada Lagartas
# 
# AUX <- RS_Serie_Histórica_Local_da_Picada_Lagarta[nrow(RS_Serie_Histórica_Local_da_Picada_Lagarta), -c(1, 2, 3, 4)]
# 
# AUX <- as.data.frame(t(AUX))
# 
# AUX[, 2] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
#               "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")
# 
# colnames(AUX) <- c("Casos", "Locais")
# 
# RS_PECONHENTOS_GRAF_LOCAL_PICADA_Lagarta_regional <- ggplot(AUX) +
#   geom_bar(aes(x = Locais,
#                y = Casos),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Local da Picada - Acidentes com Lagartas (2025)",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Casos,
#                  x = Locais,
#                  y = Casos),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 

################  Local da picada histórico

AUX <- RS_Serie_Histórica_Local_da_Picada[-c(1, nrow(RS_Serie_Histórica_Local_da_Picada)), -c(2, 3, 4)]

AUX <- apply(AUX[, 2:12], 2, sum)

AUX <- as.data.frame(AUX)

AUX[, 2] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
              "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")

colnames(AUX) <- c("Casos", "Locais")

RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_regional <- ggplot(AUX) +
  geom_bar(aes(x = Locais,
               y = Casos),
           stat = "identity",
           color = "black",
           fill = "#BC8F8F",
           linewidth = 0.8) +
  labs(title = "Local da Picada (2016 - 2024)",
       y = "Casos",
       x = NULL,
       caption = Fonte) + 
  geom_label(aes(label = Casos,
                 x = Locais,
                 y = Casos),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

############################   Raça (2016 - 2024)   ########

AUX <- RS_Serie_Historica_Geral[-c(1, nrow(RS_Serie_Historica_Geral)), c(31:36)]

AUX <- as.data.frame(apply(AUX, 2, sum))

AUX[, 2] <- c("Branca", "Preta", "Amarela", "Parda", "Indígena", "Ignorado")

colnames(AUX) <- c("Notificacoes", "Raca")

RS_PECONHENTOS_GRAF_RACA_HIST <- ggplot(AUX) +
  geom_bar(aes(x = Raca,
               y = Notificacoes),
           stat = "identity",
           color = "black",
           fill = "#2E8B57",
           linewidth = 0.8) +
  labs(title = "Notificações por Raça (2016 - 2024)",
       y = "Casos",
       x = NULL,
       caption = Fonte) + 
  geom_label(aes(label = Notificacoes,
                 x = Raca,
                 y = Notificacoes),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

############################   Raça (2025)   ########

AUX <- RS_Serie_Historica_Geral[ nrow(RS_Serie_Historica_Geral), c(31:36)]

AUX <- as.data.frame(t(AUX))

AUX[, 2] <- c("Branca", "Preta", "Amarela", "Parda", "Indígena", "Ignorado")

colnames(AUX) <- c("Notificacoes", "Raca")

RS_PECONHENTOS_GRAF_RACA <- ggplot(AUX) +
  geom_bar(aes(x = Raca,
               y = Notificacoes),
           stat = "identity",
           color = "black",
           fill = "#00FFFF",
           linewidth = 0.8) +
  labs(title = "Notificações por Raça (2025)",
       y = "Casos",
       x = NULL,
       caption = Fonte) + 
  geom_label(aes(label = Notificacoes,
                 x = Raca,
                 y = Notificacoes),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

# ################  Local da picada Serpente histórico
# 
# AUX <- RS_Serie_Histórica_Local_da_Picada_Serpente[-c(1, nrow(RS_Serie_Histórica_Local_da_Picada_Serpente)), -c(2, 3, 4)]
# 
# AUX <- apply(AUX[, 2:12], 2, sum)
# 
# AUX <- as.data.frame(AUX)
# 
# AUX[, 2] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
#               "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")
# 
# colnames(AUX) <- c("Casos", "Locais")
# 
# RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Serpente_regional <- ggplot(AUX) +
#   geom_bar(aes(x = Locais,
#                y = Casos),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Local da Picada - Acidentes com Serpentes (2016 - 2024)",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Casos,
#                  x = Locais,
#                  y = Casos),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
# ################  Local da picada Aranha histórico
# 
# AUX <- RS_Serie_Histórica_Local_da_Picada_Aranha[-c(1, nrow(RS_Serie_Histórica_Local_da_Picada_Aranha)), -c(2, 3, 4)]
# 
# AUX <- apply(AUX[, 2:12], 2, sum)
# 
# AUX <- as.data.frame(AUX)
# 
# AUX[, 2] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
#               "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")
# 
# colnames(AUX) <- c("Casos", "Locais")
# 
# RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Aranha_regional <- ggplot(AUX) +
#   geom_bar(aes(x = Locais,
#                y = Casos),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Local da Picada - Acidentes com Aranhas (2016 - 2024)",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Casos,
#                  x = Locais,
#                  y = Casos),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
# ################  Local da picada Escorpião histórico
# 
# AUX <- RS_Serie_Histórica_Local_da_Picada_Escorpiao[-c(1, nrow(RS_Serie_Histórica_Local_da_Picada_Escorpiao)), -c(2, 3, 4)]
# 
# AUX <- apply(AUX[, 2:12], 2, sum)
# 
# AUX <- as.data.frame(AUX)
# 
# AUX[, 2] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
#               "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")
# 
# colnames(AUX) <- c("Casos", "Locais")
# 
# RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Escorpiao_regional <- ggplot(AUX) +
#   geom_bar(aes(x = Locais,
#                y = Casos),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Local da Picada - Acidentes com Escorpiões (2016 - 2024)",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Casos,
#                  x = Locais,
#                  y = Casos),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 
# 
# ################  Local da picada lagartas histórico
# 
# AUX <- RS_Serie_Histórica_Local_da_Picada_Lagarta[-c(1, nrow(RS_Serie_Histórica_Local_da_Picada_Lagarta)), -c(2, 3, 4)]
# 
# AUX <- apply(AUX[, 2:12], 2, sum)
# 
# AUX <- as.data.frame(AUX)
# 
# AUX[, 2] <- c("Cabeça", "Braço", "Antebraço", "Mão", "Dedo (Mão)", 
#               "Tronco", "Coxa", "Perna", "Pé", "Dedo (Pé)", "Ignorado")
# 
# colnames(AUX) <- c("Casos", "Locais")
# 
# RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Lagarta_regional <- ggplot(AUX) +
#   geom_bar(aes(x = Locais,
#                y = Casos),
#            stat = "identity",
#            color = "black",
#            fill = "green",
#            linewidth = 0.8) +
#   labs(title = "Local da Picada - Acidentes com Lagartas (2016 - 2024)",
#        y = "Casos",
#        x = NULL,
#        caption = Fonte) + 
#   geom_label(aes(label = Casos,
#                  x = Locais,
#                  y = Casos),
#              alpha = 0.5,
#              vjust = 0.1)  +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.1)
#   )
#   ) +
#   Theme() +
#   theme(plot.caption = element_text(hjust = 0),
#         axis.text.x = element_text(angle = 75)
#   ) 

###################   Tempo de Atendimento    ##########################

AUX <- RS_Serie_Histórica_Tempo_de_Atendimento[-c(1, nrow(RS_Serie_Histórica_Tempo_de_Atendimento)), -c(2:4)]

AUX <- as.data.frame(apply(AUX[,-1], 2, sum))

AUX[, 2] <- c("0⊢1h", "1⊢3h", "3⊢6h", "6⊢2h", "12⊢4h", "24 ou +h", "Ignorado")

colnames(AUX) <- c("N", "Tempo")

AUX$Tempo <- factor(AUX$Tempo, levels = AUX$Tempo)

RS_PECONHENTOS_GRAF_TEMPO_ATEND_HIST <- ggplot(AUX, aes(x = Tempo, 
                                                        y = N)) +
  geom_bar(stat = "identity",
           color = "black",
           fill = "#E6E6FA",
           linewidth = 0.8) +
  labs(title = "Tempo entre Acidente e Atendimento (2016 - 2024)",
       subtitle = "Total de Notificações - 22ª Regional de Saúde",
       y = "Notificações",
       x = NULL,
       caption = Fonte) + 
  geom_label(aes(label = N,
                 x = Tempo,
                 y = N),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0,
                                     size = 12),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

###################   Tempo de Atendimento    ##########################

AUX <- RS_Serie_Histórica_Tempo_de_Atendimento[nrow(RS_Serie_Histórica_Tempo_de_Atendimento), -c(2:4)]

AUX <- as.data.frame(apply(AUX[,-1], 2, sum))

AUX[, 2] <- c("0⊢1h", "1⊢3h", "3⊢6h", "6⊢2h", "12⊢4h", "24 ou +h", "Ignorado")

colnames(AUX) <- c("N", "Tempo")

AUX$Tempo <- factor(AUX$Tempo, levels = AUX$Tempo)

RS_PECONHENTOS_GRAF_TEMPO_ATEND <- ggplot(AUX, aes(x = Tempo, y = N)) +
  geom_bar(stat = "identity",
           color = "black",
           fill = "#EEEBAA",
           linewidth = 0.8) +
  labs(title = "Tempo entre Acidente e Atendimento (2025)",
       subtitle = "Total de Notificações - 22ª Regional de Saúde",
       y = "Notificações",
       x = NULL,
       caption = Fonte) + 
  geom_label(aes(label = N,
                 x = Tempo,
                 y = N),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0,
                                     size = 12),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

##################   Gráfico SIES  Sem Epi   ########################

#######  Soro antibotrópico    #####################

AUX <- RS22_PECONHENTOS_2025_SE_SIES_ANTIBOTROPICO[str_detect(RS22_PECONHENTOS_2025_SE_SIES_ANTIBOTROPICO$Ano, "2025"),]

AUX <- as.data.frame(t(AUX))

AUX[, 2] <- rownames(AUX)

colnames(AUX) <- c("Quantidade", "SE")

AUX <- AUX[-1,]

AUX[, 1] <- as.numeric(AUX[, 1])

levels(AUX$SE)

AUX$SE <- factor(AUX$SE, levels = AUX$SE)

RS_PECONHENTOS_SIES_ANTIBOTROPICO <- ggplot(AUX, 
                                            aes(x = SE)) +
  geom_bar(aes(y = Quantidade),
           stat = "identity",
           color = "black",
           fill = "#F0E68C",
           linewidth = 0.8) +
  labs(title = "Ampolas de Soro Antibotrópico Dispensadas por Semana Epidemiológica (2025)",
       y = "Ampolas Dispensadas",
       x = "Semana Epidemiológica",
       caption = Fonte3) + 
  geom_label(aes(label = Quantidade,
                 x = as.factor(SE),
                 y = Quantidade),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_x_discrete(breaks = as.factor(AUX$SE), 
                   label = AUX$SE ) +
  scale_y_discrete(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  )

#######  Soro crotálico    #####################

AUX <- RS22_PECONHENTOS_2025_SE_SIES_ANTICROTALICO[str_detect(RS22_PECONHENTOS_2025_SE_SIES_ANTICROTALICO$Ano, "2025"), ]

AUX <- as.data.frame(t(AUX))

AUX[, 2] <- rownames(AUX)

colnames(AUX) <- c("Quantidade", "SE")

AUX <- AUX[-1,]

AUX[, 1] <- as.numeric(AUX[, 1])

levels(AUX$SE)

AUX$SE <- factor(AUX$SE, levels = AUX$SE)

RS_PECONHENTOS_SIES_ANTICROTALICO <- ggplot(AUX, aes(x = SE)) +
  geom_bar(aes(y = Quantidade),
           stat = "identity",
           color = "black",
           fill = "#D2B48C",
           linewidth = 0.8) +
  labs(title = "Ampolas de Soro Anticrotálico Dispensadas por Semana Epidemiológica (2025)",
       y = "Ampolas Dispensadas",
       x = "Semana Epidemiológica",
       caption = Fonte3) + 
  geom_label(aes(label = Quantidade,
                 x = as.factor(SE),
                 y = Quantidade),
             alpha = 0.5,
             vjust = 0.1)  +
  scale_x_discrete(breaks = as.factor(AUX$SE), 
                   label = AUX$SE ) +
  scale_y_discrete(expand = expansion(mult = c(0, 0.1)
  )
  ) +
  Theme() +
  theme(legend.position = "bottom",  
        legend.title = element_text(face = "bold",
                                    size = 14), 
        axis.text.x = element_text(angle = 0),
        legend.text = element_text(size = 14), 
        plot.subtitle = element_text(hjust = 0),
        plot.caption = element_text(size = 12,
                                    hjust = 0),
        plot.title = element_text(hjust = 0, 
                                  face = "bold",
                                  size = 20)    
  ) 
