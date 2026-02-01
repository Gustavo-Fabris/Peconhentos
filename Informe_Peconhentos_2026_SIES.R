#########################################   SIES   ####################################################

#######################################   Antibotrópico   ############################################

SIES_SORO_ANTIBOTROPICO[, 8] <- c(1: nrow(SIES_SORO_ANTIBOTROPICO))

SIES_SORO_ANTIBOTROPICO <- SIES_SORO_ANTIBOTROPICO[, c(8, 1:7)]

AUX <- format(as.Date(SIES_SORO_ANTIBOTROPICO$Data, "%d/%m/%Y"), "%Y-%m-%d")

AUX <- as.Date(AUX)

SIES_SORO_ANTIBOTROPICO[, 9] <- epiweek(AUX)

SIES_SORO_ANTIBOTROPICO[, 10] <- str_sub(SIES_SORO_ANTIBOTROPICO$Data, start = 7, end = 10)

colnames(SIES_SORO_ANTIBOTROPICO)[c(1, 9, 10)] <- c("Ordem", "SE", "Ano")

AUX <- matrix(data = NA, 
              nrow = 6, 
              ncol = 54)

AUX <- as.data.frame(AUX)

colnames(AUX)[1] <- "Ano" 

AUX[,1] <- c("2020", "2021", "2022", "2023", "2024", "2025")

colnames (AUX)[2:54] <- c(1:53)

N <- 1

O <- 2

for (j in 1:53){
  for (i in SIES_SORO_ANTIBOTROPICO[, 10]){
    AUX[which(AUX == i), O] <- as.integer(SIES_SORO_ANTIBOTROPICO %>%
                                            filter(Ano == i &
                                                     SE == N)%>%
                                            summarise(O = sum(Quantidade))
                                          
    )
  }
  N <- N +1
  O <- O +1
}

assign(paste0("RS", RS, "_PECONHENTOS_2025_SE_SIES_ANTIBOTROPICO"), AUX)

write.csv (assign(paste0("RS", RS, "_PECONHENTOS_2025_SE_SIES_ANTIBOTROPICO"), AUX), 
           paste0("Tabulacoes_R/Peconhentos/RS", RS, "_PECONHENTOS_2025_SE_SIES_ANTIBOTROPICO.csv"), 
           row.names = FALSE)

#######################################   Anticrotálico   ############################################

SIES_SORO_ANTICROTALICO[, 8] <- c(1: nrow(SIES_SORO_ANTICROTALICO))

SIES_SORO_ANTICROTALICO <- SIES_SORO_ANTICROTALICO[, c(8, 1:7)]

AUX <- format(as.Date(SIES_SORO_ANTICROTALICO$Data, "%d/%m/%Y"), "%Y-%m-%d")

AUX <- as.Date(AUX)

SIES_SORO_ANTICROTALICO[, 9] <- epiweek(AUX)

SIES_SORO_ANTICROTALICO[, 10] <- str_sub(SIES_SORO_ANTICROTALICO$Data, start = 7, end = 10)

colnames(SIES_SORO_ANTICROTALICO)[c(1, 9, 10)] <- c("Ordem", "SE", "Ano")

AUX <- matrix(data = NA, 
              nrow = 6, 
              ncol = 54)

AUX <- as.data.frame(AUX)

colnames(AUX)[1] <- "Ano" 

AUX[,1] <- c("2020", "2021", "2022", "2023", "2024", "2025")

colnames (AUX)[2:54] <- c(1:53)

N <- 1

O <- 2

for (j in 1:53){
  for (i in SIES_SORO_ANTICROTALICO[, 10]){
    AUX[which(AUX == i), O] <- as.integer(SIES_SORO_ANTICROTALICO %>%
                                            filter(Ano == i &
                                                     SE == N)%>%
                                            summarise(O = sum(Quantidade))
                                          
    )
  }
  N <- N +1
  O <- O +1
}


assign(paste0("RS", RS, "_PECONHENTOS_2025_SE_SIES_ANTICROTALICO"), AUX)

write.csv (assign(paste0("RS", RS, "_PECONHENTOS_2025_SE_SIES_ANTICROTALICO"), AUX), 
           paste0("Tabulacoes_R/Peconhentos/RS", RS, "_PECONHENTOS_2025_SE_SIES_ANTICROTALICO.csv"), 
           row.names = FALSE)

