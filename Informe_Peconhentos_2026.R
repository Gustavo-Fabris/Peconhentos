rm(list =ls())

####Indicando Diretório de Trabalho.#####

setwd("/home/gustavo/Área de trabalho/Análise_de_Dados/")

####Planilha com os dados dos municípios e com os códigos do IBGE. Será utilizada nos for loops para buscar dados######## 
####dos municípios e vinculá-los com os dados da base DBF do SINAN#######################################################

BASE_IBGE<-read.csv(file="Base_de_Dados/Auxiliares/Planilha_Base_IBGE.csv", 
                    header=TRUE, 
                    sep=",")

###Libraries###

library(rio)
library(ggplot2)
library(tidyverse)
library(dbplyr)
library(kableExtra)
library(sf)
library(ggspatial)
library(gt)

############################################################################################
####   Definindo o objeto RS para servir de apoio para    ##################################
####    buscar dados de todas as RS. Usar 1, 2, 3..., 21, 22    ############################
############################################################################################

RS <- 22   #####  Deve-se colocar AQUI a Regional

############################################################################################
########  Identificando os anos que entrarão na análise do Informe  ########################
############################################################################################

Anos_Analise <- c(##  "2015",
  "2016",
  "2017",
  "2018",
  "2019",
  "2020",
  "2021",
  "2022",
  "2023",
  "2024",
  "2025"
)

######   Criando objeto ID_REG. Será utilizado para selecionar
######   RS no DBF do SINAN ONLINE.

ID_REG <- as.data.frame(BASE_IBGE[which(BASE_IBGE$RS == RS), 6])

ID_REG <- as.numeric(ID_REG[1,1])

#########   Criando objeto Fonte para ser utilizado pelos gráficos   ######

Fonte <- "Fonte: SINAN. Base DBF acessada em 29/08/2025. Dados Sujeitos a alteração."
Fonte1 <- "Fonte: Controle Interno 22ª Regional de Saúde."
Fonte2 <- "Fonte: SINAP. Acesso em 29/08/2025. Dados sujeitos a alteração."
Fonte3 <- "Fonte: SIES. Acesso em 29/08/2025. Dados correspondentes a data da baixa do imunobiológico no sistema"

####   Estabelecendo o número de municípios em cada RS

nrow <- NROW(BASE_IBGE[which(BASE_IBGE$RS == RS), 1])

SINAP <- read.csv(file = paste0("Base_de_Dados/SINAP/SINAP_ENCAMINHADOS.csv"),
                  header = TRUE,
                  sep = ",")

CE_BASE_Notificados <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS", RS,"_CE_BASE_Notificados.csv"),
                                header = TRUE,
                                sep = ",")

SIES_SORO_ANTIBOTROPICO <- read.csv(file = "Base_de_Dados/SIES/SIES_SORO_ANTIBOTROPICO.csv",
                                    header = TRUE,
                                    sep = ",")

SIES_SORO_ANTICROTALICO <- read.csv(file = "Base_de_Dados/SIES/SIES_SORO_ANTICROTALICO.csv",
                                    header = TRUE,
                                    sep = ",")

CE_BASE_ARANHAS_Notificados <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS", RS,"_CE_BASE_ARANHAS_Notificados.csv"),
                                        header = TRUE,
                                        sep = ",")

CE_BASE_SERPENTES_Notificados <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS", RS,"_CE_BASE_SERPENTES_Notificados.csv"),
                                          header = TRUE,
                                          sep= ",")

CE_BASE_ESCORPIOES_Notificados <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS", RS,"_CE_BASE__ESCORPIOES_Notificados.csv"),
                                           header = TRUE,
                                           sep = ",")

CE_BASE_ABELHAS_Notificados <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS", RS,"_CE_BASE_ABELHAS_Notificados.csv"),
                                        header = TRUE,
                                        sep = ",")

CE_BASE_LAGARTAS_Notificados <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS", RS,"_CE_BASE_LAGARTAS_Notificados.csv"),
                                         header = TRUE,
                                         sep = ",")

CE_BASE_OUTROS_Notificados <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS", RS,"_CE_BASE_OUTROS_Notificados.csv"),
                                       header = TRUE,
                                       sep = ",")

RS_Serie_Historica_Geral <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Historica_Geral.csv"),
                                     header = TRUE,
                                     sep = ",")

RS_Serie_Histórica_Tempo_de_Atendimento <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Histórica_Tempo_de_Atendimento.csv"),
                                                    header = TRUE,
                                                    sep = ",")

RS_Serie_Histórica_Local_da_Picada <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Histórica_Local_da_Picada.csv"),
                                               header = TRUE,
                                               sep = ",")

RS_Serie_Histórica_Local_da_Picada_Aranha <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Histórica_Local_da_Picada_Aranha.csv"),
                                                      header = TRUE,
                                                      sep = ",")

RS_Serie_Histórica_Local_da_Picada_Serpente <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Histórica_Local_da_Picada_Serpente.csv"),
                                                        header = TRUE,
                                                        sep = ",")

RS_Serie_Histórica_Local_da_Picada_Escorpiao <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Histórica_Local_da_Picada_Escorpiao.csv"),
                                                         header = TRUE,
                                                         sep = ",")

RS_Serie_Histórica_Local_da_Picada_Lagarta <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Histórica_Local_da_Picada_Lagarta.csv"),
                                                       header = TRUE,
                                                       sep = ",")

RS_Serie_Historica_Obitos <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Historica_Obitos.csv"),
                                      header = TRUE,
                                      sep = ",")

RS_Serie_Historica_Tipo_Acid <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Historica_Tipo_Acid.csv"),
                                         header = TRUE,
                                         sep = ",")

RS_Serie_Historica_Tipo_Acid_Municipios <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Historica_Tipo_Acid_Municipios.csv"),
                                                    header = TRUE,
                                                    sep = ",")

RS_Serie_Historica_Tipo_Acid_Serpente <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Historica_Tipo_Acid_Serpente.csv"),
                                                  header = TRUE,
                                                  sep = ",")  

RS_Serie_Historica_Tipo_Acid_Aranha <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Historica_Tipo_Acid_Aranha.csv"),
                                                header = TRUE,
                                                sep = ",")

RS_Serie_Historica_Tipo_Acid_Lagarta <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS_Serie_Historica_Tipo_Acid_Lagarta.csv"),
                                                 header = TRUE,
                                                 sep = ",")

RS_SINAN_Piramide <- read.csv(file = "Tabulacoes_R/Peconhentos/RS_SINAN_Piramide.csv",
                              header = TRUE,
                              sep = ",")

RS_PECONHENTOS_2024_Incidencia <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS", RS,"_PECONHENTOS_2024_TIPO_ACID.csv"),
                                           header = TRUE,
                                           sep = ",")

RS_PECONHENTOS_2023_Incidencia  <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS", RS,"_PECONHENTOS_2023_TIPO_ACID.csv"),
                                            header = TRUE,
                                            sep = ",")

RS_PECONHENTOS_2022_Incidencia  <- read.csv(file = paste0("Tabulacoes_R/Peconhentos/RS", RS,"_PECONHENTOS_2022_TIPO_ACID.csv"),
                                            header = TRUE,
                                            sep = ",")

SHAPEFILE_REGIONAL <- st_read("/home/gustavo/Área de trabalho/Análise_de_Dados/Shapefiles/22ª_Regional_de_Saúde/22ª_Regional_de_Saúde.shp")

SHAPEFILE_REGIONAL_Dissolvido <- st_read("/home/gustavo/Área de trabalho/Análise_de_Dados/Shapefiles/22ª_Regional_de_Saúde/22ª_Regional_de_Saúde_Dissolvido.shp")

###############################################################################

source("Informe_Peconhentos_2026_SINAN_Tabelas.R")

source("Informe_Peconhentos_2026_Qualifica_SINAN.R")

source("Informe_Peconhentos_2026_SIES.R")

source("Informe_Peconhentos_2026_Canais_Endemicos.R")

source("Informe_Peconhentos_2026_Graficos_Geral.R")

source("Informe_Peconhentos_2026_Tabelas_GT.R")

source("Informe_Peconhentos_2026_Mapas.R")

######################################################################################################################################
###############################################  Salvando Gráficos, Tabelas e Mapas  #################################################

########################  Gráficos   ###############################################

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_CE_Geral_Pag_08_A.png", 
       plot = RS_PECONHENTOS_GRAF_CE_Geral,     
       width = 50,             
       height = 20,           
       units = "cm",           
       dpi = 300) 

# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_CE_Serpente_Pag_09_C.png", 
#        plot = RS_PECONHENTOS_GRAF_CE_Serpentes,     
#        width = 50,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300) 
# 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_CE_Aranha_Pag_09_A.png", 
       plot = RS_PECONHENTOS_GRAF_CE_Aranhas,     
       width = 50,             
       height = 20,           
       units = "cm",           
       dpi = 300) 


# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_CE_Escorpiao_Pag_00.png", 
#        plot = RS_PECONHENTOS_GRAF_CE_Escorpiao,     
#        width = 50,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300) 
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_CE_Abelha_Pag_00.png", 
#        plot = RS_PECONHENTOS_GRAF_CE_Abelha ,     
#        width = 50,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300) 
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_CE_Lagarta_Pag_00.png", 
#        plot = RS_PECONHENTOS_GRAF_CE_Lagarta,     
#        width = 50,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300) 
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_CE_Outros_Pag_.png", 
#        plot = RS_PECONHENTOS_GRAF_CE_Outros,     
#        width = 50,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_SERIE_HIST_Geral_Pag_08_B.png", 
       plot = RS_PECONHENTOS_GRAF_SERIE_HIST_Geral,     
       width = 50,             
       height = 15,           
       units = "cm",           
       dpi = 300) 

# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_SERIE_HIST_Serpente_Pag.png", 
#        plot = RS_PECONHENTOS_GRAF_SERIE_HIST_Serpente,     
#        width = 50,             
#        height = 15,           
#        units = "cm",           
#        dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_SERIE_HIST_Aranhas_Pag_09_B.png", 
       plot = RS_PECONHENTOS_GRAF_SERIE_HIST_Aranha,     
       width = 50,             
       height = 15,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_SERIE_HIST_DEMAIS_09_C.png", 
       plot = RS_PECONHENTOS_GRAF_SERIE_HIST_DEMAIS,     
       width = 50,             
       height = 15,           
       units = "cm",           
       dpi = 300)

# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_SERIE_HIST_Escorpiao_Pag.png", 
#        plot = RS_PECONHENTOS_GRAF_SERIE_HIST_Escorpiao,     
#        width = 50,             
#        height = 15,           
#        units = "cm",           
#        dpi = 300) 
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_SERIE_HIST_Abelha_Pag.png", 
#        plot = RS_PECONHENTOS_GRAF_SERIE_HIST_Abelha,     
#        width = 50,             
#        height = 15,           
#        units = "cm",           
#        dpi = 300) 
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_SERIE_HIST_Lagarta_Pag.png", 
#        plot = RS_PECONHENTOS_GRAF_SERIE_HIST_Lagarta,     
#        width = 50,             
#        height = 15,           
#        units = "cm",           
#        dpi = 300) 
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_SERIE_HIST_Outros_Pag.png", 
#        plot = RS_PECONHENTOS_GRAF_SERIE_HIST_Outros,     
#        width = 50,             
#        height = 15,           
#        units = "cm",           
#        dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_Incidencia_1_Pag_10_A.png", 
       plot = RS_PECONHENTOS_GRAF_Incidencia_01,     
       width = 50,             
       height = 20,           
       units = "cm",           
       dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_Incidencia_02_Pag_10_B.png", 
       plot = RS_PECONHENTOS_GRAF_Incidencia_02,     
       width = 50,             
       height = 20,           
       units = "cm",           
       dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_RACA_HIST_11_E.png", 
       plot = RS_PECONHENTOS_GRAF_RACA_HIST,     
       width = 32,             
       height = 20,           
       units = "cm",           
       dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_RACA_11_F.png", 
       plot = RS_PECONHENTOS_GRAF_RACA,     
       width = 32,             
       height = 20,           
       units = "cm",           
       dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_ZONA_REGIONAL_Historico_Pag_12_A.png", 
       plot = RS_PECONHENTOS_GRAF_ZONA_REGIONAL_Historico,     
       width = 32,             
       height = 20,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_ZONA_REGIONAL_Pag_12_C.png", 
       plot = RS_PECONHENTOS_GRAF_ZONA_REGIONAL,     
       width = 32,             
       height = 20,           
       units = "cm",           
       dpi = 300) 

# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/RS_PECONHENTOS_GRAF_SEXO_HIST_Pag.png", 
#        plot = RS_PECONHENTOS_GRAF_SEXO_HIST,     
#        width = 30,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_SEXO_Pag_11_B.png", 
       plot = RS_PECONHENTOS_GRAF_SEXO,     
       width = 30,             
       height = 20,           
       units = "cm",           
       dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_PIRAMIDE_Pag_11_A.png", 
       plot = RS_PECONHENTOS_GRAF_PIRAMIDE,     
       width = 26,             
       height = 20,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_PIRAMIDE_HIST_Pag_10_D.png", 
       plot = RS_PECONHENTOS_GRAF_PIRAMIDE_HIST,     
       width = 26,             
       height = 20,           
       units = "cm",           
       dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_SERIE_HIST_Escolaridade_Pag_11C.png", 
       plot = RS_PECONHENTOS_GRAF_SERIE_HIST_Escolaridade,     
       width = 40,             
       height = 20,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_Escolaridade_Pag_11_D.png", 
       plot = RS_PECONHENTOS_GRAF_Escolaridade,     
       width = 40,             
       height = 20,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_TIPO_ACID_14_E.png", 
       plot = RS_PECONHENTOS_GRAF_TIPO_ACID,     
       width = 28,             
       height = 20,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_TIPO_ACID_HIST_12_E.png", 
       plot = RS_PECONHENTOS_GRAF_TIPO_ACID_HIST,     
       width = 32,             
       height = 16,           
       units = "cm",           
       dpi = 300)

# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Serpente.png", 
#        plot = RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Serpente,     
#        width = 24,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300) 

# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Aranha.png", 
#        plot = RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Aranha,     
#        width = 24,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Abelha.png", 
#        plot = RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Abelha,     
#        width = 24,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Escorpiao.png", 
#        plot = RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Escorpiao,     
#        width = 24,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Lagarta.png", 
#        plot = RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Lagarta,     
#        width = 24,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Outros.png", 
#        plot = RS_PECONHENTOS_GRAF_TIPO_ACID_Municipios_Outros,     
#        width = 24,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_LOCAL_PICADA_regional_Pag_16_A.png", 
       plot = RS_PECONHENTOS_GRAF_LOCAL_PICADA_regional,     
       width = 33,             
       height = 20,           
       units = "cm",           
       dpi = 300)

# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_LOCAL_PICADA_Serpente_regional.png", 
#        plot = RS_PECONHENTOS_GRAF_LOCAL_PICADA_Serpente_regional,     
#        width = 29,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)

# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_LOCAL_PICADA_Aranha_regional.png", 
#        plot = RS_PECONHENTOS_GRAF_LOCAL_PICADA_Aranha_regional,     
#        width = 29,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_LOCAL_PICADA_Escorpiao_regional.png", 
#        plot = RS_PECONHENTOS_GRAF_LOCAL_PICADA_Escorpiao_regional,     
#        width = 29,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_LOCAL_PICADA_Lagarta_regional.png", 
#        plot = RS_PECONHENTOS_GRAF_LOCAL_PICADA_Lagarta_regional,     
#        width = 29,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_regional_Pag_15_E.png", 
       plot = RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_regional,     
       width = 33,             
       height = 20,           
       units = "cm",           
       dpi = 300)

# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Serpente_regional.png", 
#        plot = RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Serpente_regional,     
#        width = 29,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Aranha_regional.png", 
#        plot = RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Aranha_regional,     
#        width = 29,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Escorpiao_regional.png", 
#        plot = RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Escorpiao_regional,     
#        width = 29,             
#        height = 20,           
#        units = "cm",           
#        dpi = 300)
# 
# ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Lagarta_regional.png", 
#        plot = RS_PECONHENTOS_GRAF_LOCAL_PICADA_Historico_Lagarta_regional,     
#        width = 32,             
#        height = 16,           
#        units = "cm",           
#        dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_SIES_ANTIBOTROPICO_Pag_17_A.png", 
       plot = RS_PECONHENTOS_SIES_ANTIBOTROPICO,     
       width = 50,             
       height = 15,           
       units = "cm",           
       dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_SIES_ANTICROTALICO_Pag_17B.png", 
       plot = RS_PECONHENTOS_SIES_ANTICROTALICO,     
       width = 50,             
       height = 15,           
       units = "cm",           
       dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_TEMPO_ATEND_HIST_Pag_16_C.png", 
       plot = RS_PECONHENTOS_GRAF_TEMPO_ATEND_HIST,     
       width = 32,             
       height = 16,           
       units = "cm",           
       dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_GRAF_TEMPO_ATEND_Pag_16_E.png", 
       plot = RS_PECONHENTOS_GRAF_TEMPO_ATEND,     
       width = 32,             
       height = 16,           
       units = "cm",           
       dpi = 300)

#######################################    Tabelas  ##################################################################

gtsave(data = RS_PECONHENTOS_TAB_LOCAL_PICADA,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_LOCAL_PICADA_Pag_16_B.png")

gtsave(data = RS_PECONHENTOS_TAB_LOCAL_PICADA_HIST,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_LOCAL_PICADA_HIST_Pag_15_F.png")

gtsave(data = RS_PECONHENTOS_TAB_TIPO_ACID_HIST,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TIPO_ACID_HIST_Pag_13_A.png")

gtsave(data = RS_PECONHENTOS_TAB_TIPO_ACID_HIST_Serpente,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TIPO_ACID_HIST_Serpente_Pag_13_B.png")

gtsave(data = RS_PECONHENTOS_TAB_TIPO_ACID_HIST_Aranha,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TIPO_ACID_HIST_Aranha_Pag_13_D.png")

gtsave(data = RS_PECONHENTOS_TAB_TIPO_ACID_HIST_Lagarta,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TAB_TIPO_ACID_HIST_Lagarta_Pag_14_A.png")

gtsave(data = RS_PECONHENTOS_TAB_ZONA_OCORRENCIA_HIST,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_ZONA_HIST_Pag12_B.png")

gtsave(data = RS_PECONHENTOS_TAB_ZONA_OCORRENCIA_Municipios,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_ZONA_Municipios_Pag_12_D.png")

gtsave(data = RS_PECONHENTOS_TAB_SEXO_HIST,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_SEXO_HIST_Pag_10_D.png")

gtsave(data = RS_PECONHENTOS_TAB_SINAP_GERAL,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_SINAP_GERAL_Pag_19_B.png")

gtsave(data = RS_PECONHENTOS_TAB_SINAP_Laudos_1,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_SINAP_Laudos_1_Pag_20.png")

gtsave(data = RS_PECONHENTOS_TAB_SINAP_Laudos_2,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_SINAP_Laudos_2_Pag_21.png")

gtsave(data = RS_PECONHENTOS_TAB_TIPO_ACID_Municipios,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TIPO_ACID_Municipios_Pag_15_A.png")

gtsave(data = RS_PECONHENTOS_TAB_TIPO_ACID_Municipios_Serpente,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TIPO_ACID_Municipios_Serpente_Pag_15_B.png")

gtsave(data = RS_PECONHENTOS_TAB_TIPO_ACID_Municipios_Aranha,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TIPO_ACID_Municipios_Aranha_15_C.png")

gtsave(data = RS_PECONHENTOS_TAB_TIPO_ACID_Municipios_lagarta,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TIPO_ACID_Municipios_Lagarta_15_D.png")

gtsave(data = RS_PECONHENTOS_TAB_TIPO_SINAN_ENCERRAMENTO,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TIPO_SINAN_ENCERRAMENTO_Pag_18_A.png")

gtsave(data = RS_PECONHENTOS_TAB_TIPO_SINAN_INCONSISTENCIAS_Serpentes,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TIPO_SINAN_INCONSISTENCIAS_Serpentes_Pag_18_B.png")

gtsave(data = RS_PECONHENTOS_TAB_TIPO_SINAN_INCONSISTENCIAS_Outros,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TIPO_SINAN_INCONSISTENCIAS_Outros_Pag_18_C.png")

gtsave(data = RS_PECONHENTOS_TAB_OBITOS,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_OBITOS_Pag_17_D.png")

gtsave(data = RS_PECONHENTOS_TAB_OBITOS_HIST,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_OBITOS_HIST_Pag_17_C.png")

gtsave(data = RS_PECONHENTOS_TAB_TEMPO_ATEND,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TEMPO_ATEND_Pag_16_D.png")

gtsave(data = RS_PECONHENTOS_TAB_TEMPO_ATEND_HIST,
       filename = "/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_TAB_TEMPO_ATEND_HIST_Pag_16_F.png")

#######################################    Mapas     #################################################################################

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAPA_REDE_SORO_ESC_Pag_04_B.png", 
       plot = RS_PECONHENTOS_MAPA_REDE_SORO_ESC,     
       width = 32,             
       height = 30,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAPA_REDE_Ivaipora_Pag_05_A.png", 
       plot = RS_PECONHENTOS_MAPA_REDE_Ivaipora,     
       width = 32,             
       height = 30,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAPA_REDE_SJI.Pag_06_A.png", 
       plot = RS_PECONHENTOS_MAPA_REDE_SJI,     
       width = 34,             
       height = 30,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAPA_REDE_Nova_Tebas_Pag_08_A.png", 
       plot = RS_PECONHENTOS_MAPA_REDE_Nova_Tebas,     
       width = 40,             
       height = 30,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAPA_REDE_MRI_Pag_07_A.png", 
       plot = RS_PECONHENTOS_MAPA_REDE_MRI,     
       width = 32,             
       height = 30,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAPA_REDE_Lunardelli_Pag_08_C.png", 
       plot = RS_PECONHENTOS_MAPA_REDE_Lunardelli,     
       width = 32,             
       height = 30,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAPA_ESCORPIOES_Pag_04_A.png", 
       plot = RS_PECONHENTOS_MAPA_ESCORPIOES,     
       width = 32,             
       height = 30,           
       units = "cm",           
       dpi = 300)

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAPA_SINAP_Amostras_Pag_19_A.png", 
       plot = RS_PECONHENTOS_MAPA_SINAP_Amostras,     
       width = 32,             
       height = 30,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAP_ACID_ABELHA_HIST_Pag_14_C.png", 
       plot = RS_PECONHENTOS_MAP_ACID_ABELHA_HIST,     
       width = 32,             
       height = 30,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAP_ACID_ESCORPIAO_HIST_Pag_14_D.png", 
       plot = RS_PECONHENTOS_MAP_ACID_ESCORPIAO_HIST,     
       width = 32,             
       height = 30,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAP_ACID_ARANHAS_HIST_Pag_13_E.png", 
       plot = RS_PECONHENTOS_MAP_ACID_ARANHAS_HIST,     
       width = 32,             
       height = 30,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAP_ACID_SERPENTES_HIST_Pag_13_C.png", 
       plot = RS_PECONHENTOS_MAP_ACID_SERPENTES_HIST,     
       width = 32,             
       height = 30,           
       units = "cm",           
       dpi = 300) 

ggsave("/home/gustavo/Área de trabalho/Análise_de_Dados/Imagens/PECONHENTOS/RS_PECONHENTOS_MAP_ACID_LAGARTA_HIST_Pag_14_B.png", 
       plot = RS_PECONHENTOS_MAP_ACID_LAGARTA_HIST,     
       width = 32,             
       height = 30,           
       units = "cm",           
       dpi = 300) 


