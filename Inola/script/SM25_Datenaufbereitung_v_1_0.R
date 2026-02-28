
setwd("~/Dokumente/=Uni=/=Eigene Lehre=/=WiSe 2025_26=/=B_IMMS_22_WiSe_2025_26=/Datenauswertung_Befragung_B_IMMS_22_WiSe_25_26/Output")

S <- read.csv("~/Dokumente/=Uni=/=Eigene Lehre=/=WiSe 2025_26=/=B_IMMS_22_WiSe_2025_26=/Datenauswertung_Befragung_B_IMMS_22_WiSe_25_26/data_project_1066069_2026_01_12_Stand_P_Only.csv", sep=";")
W <- read.csv("~/Dokumente/=Uni=/=Eigene Lehre=/=WiSe 2025_26=/=B_IMMS_22_WiSe_2025_26=/Datenauswertung_Befragung_B_IMMS_22_WiSe_25_26/data_project_1084836_2026_01_12_Walk_P_Only.csv", sep=";")

S[S == -99] <- NA
W[W == -99] <- NA

S$dispcode <- NULL
S$duration <- NULL
S[ ,15] <- NULL

W$dispcode <- NULL
W$duration <- NULL
W[,15:19] <- NULL

names(S)
names(W)

new_names <- c("ID","SM_01","SM_02","SM_03","SM_04","SM_05","SM_06","SM_07","SM_08","SM_09","SM_10","SM_11","SM_12","SM_13")
names(S) <- new_names
names(W) <- new_names

S$Mode <- 1
W$Mode <- 2

names(S)
names(W)

SM_2025 <- rbind(S, W)

SM_2025a <- SM_2025[,-(2:14)]
SM_2025b <- SM_2025[,2:14]

SM_2025c <- cbind(SM_2025a, SM_2025b)
SM_2025 <- SM_2025c

rm(SM_2025a)
rm(SM_2025b)
rm(SM_2025c)

test <- subset(SM_2025, !is.na(SM_2025$SM_01))

rowSums(!is.na(SM_2025[,3:15]))
rowSums(!is.na(SM_2025[,3:15]))
table(rowSums(!is.na(SM_2025[,3:15])) > 0)

SM_2025_test <- subset(SM_2025, rowSums(!is.na(SM_2025[,3:15])) > 0)
SM_2025 <- SM_2025_test

table(SM_2025$Mode)
SM_2025$ID2 <- NA
for(i in 1:27){
  SM_2025$ID2[i] <- ifelse(SM_2025$Mode[i]==1,2000+i,NA)
}

for(i in 28:48){
  SM_2025$ID2[i] <- ifelse(SM_2025$Mode[i]==2,3000+i,NA)
}

SM_2025$ID <- SM_2025$ID2
SM_2025$ID
SM_2025$ID2 <- NULL


save(SM_2025, file = "SM_2025.RData")
#load(file = "SM_2025.RData")

## Page_1


sensor_split <- strsplit(SM_2025$SM_01, ",")
max_len <- max(sapply(sensor_split, length))


SM_P1 <- SM_2025[ ,1:2]
SM_P1$Page <- 1 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P1[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}


## Page_2


sensor_split <- strsplit(SM_2025$SM_02, ",")
max_len <- max(sapply(sensor_split, length))


SM_P2 <- SM_2025[ ,1:2]
SM_P2$Page <- 2 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P2[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}


## Page_3


sensor_split <- strsplit(SM_2025$SM_03, ",")
max_len <- max(sapply(sensor_split, length))


SM_P3 <- SM_2025[ ,1:2]
SM_P3$Page <- 3 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P3[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}

## Page_4


sensor_split <- strsplit(SM_2025$SM_04, ",")
max_len <- max(sapply(sensor_split, length))


SM_P4 <- SM_2025[ ,1:2]
SM_P4$Page <- 4 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P4[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}

## Page_5


sensor_split <- strsplit(SM_2025$SM_05, ",")
max_len <- max(sapply(sensor_split, length))


SM_P5 <- SM_2025[ ,1:2]
SM_P5$Page <- 5 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P5[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}

## Page_6


sensor_split <- strsplit(SM_2025$SM_06, ",")
max_len <- max(sapply(sensor_split, length))


SM_P6 <- SM_2025[ ,1:2]
SM_P6$Page <- 6 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P6[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}

## Page_7


sensor_split <- strsplit(SM_2025$SM_07, ",")
max_len <- max(sapply(sensor_split, length))


SM_P7 <- SM_2025[ ,1:2]
SM_P7$Page <- 7 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P7[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}

## Page_8


sensor_split <- strsplit(SM_2025$SM_08, ",")
max_len <- max(sapply(sensor_split, length))


SM_P8 <- SM_2025[ ,1:2]
SM_P8$Page <- 8 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P8[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}

## Page_9


sensor_split <- strsplit(SM_2025$SM_09, ",")
max_len <- max(sapply(sensor_split, length))


SM_P9 <- SM_2025[ ,1:2]
SM_P9$Page <- 9 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P9[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}


## Page_10


sensor_split <- strsplit(SM_2025$SM_10, ",")
max_len <- max(sapply(sensor_split, length))


SM_P10 <- SM_2025[ ,1:2]
SM_P10$Page <- 10 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P10[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}

## Page_11


sensor_split <- strsplit(SM_2025$SM_11, ",")
max_len <- max(sapply(sensor_split, length))


SM_P11 <- SM_2025[ ,1:2]
SM_P11$Page <- 11 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P11[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}


## Page_12


sensor_split <- strsplit(SM_2025$SM_12, ",")
max_len <- max(sapply(sensor_split, length))


SM_P12 <- SM_2025[ ,1:2]
SM_P12$Page <- 12 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P12[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}


## Page_13


sensor_split <- strsplit(SM_2025$SM_13, ",")
max_len <- max(sapply(sensor_split, length))


SM_P13 <- SM_2025[ ,1:2]
SM_P13$Page <- 13 


for(i in 1:max_len) {
  col_name <- sprintf("SM%05d", i)
  SM_P13[[col_name]] <- sapply(sensor_split, function(x) if(length(x) >= i) as.numeric(x[i]) else NA)
}


library(dplyr)
SM_2025_Ready <- NA
SM_2025_Ready <- bind_rows(SM_P1, SM_P2, SM_P3, SM_P4, SM_P5, SM_P6, SM_P7, SM_P8, SM_P9, SM_P10, SM_P11,SM_P12,SM_P13 )

SM_2025_Ready_test <- subset(SM_2025_Ready, rowSums(SM_2025_Ready[,4:13110],na.rm=T)> 0)
SM_2025_Ready <- SM_2025_Ready_test
rm(SM_2025_Ready_test)

save(SM_2025_Ready, file = "SM_2025_Ready.RData")

#----------------------------------

setwd("~/Dokumente/=Uni=/=Eigene Lehre=/=WiSe 2025_26=/=B_IMMS_22_WiSe_2025_26=/Datenauswertung_Befragung_B_IMMS_22_WiSe_25_26/Output")

load(file = "SM_2025_Ready.RData")


SM25 <- NULL
SM25 <- SM_2025_Ready


SM25$rowMean <- apply(SM25[ ,4:13110], 1, mean, na.rm = TRUE)

SM25$rowGeoMean <- apply(SM25[ ,4:13110], 1, (function(x) {
  exp(mean(log(x[x > 0]), na.rm = TRUE))
}))  # Geometrisches Mittel

SM25$rowHarmMean <- apply(SM25[ ,4:13110], 1, (function(x) {
  1/mean(1/x[x != 0], na.rm = TRUE) 
})) # Harmonisches Mittel

SM25$rowMed <- apply(SM25[ ,4:13110], 1, median, na.rm = TRUE)

SM25$rowVar <- apply(SM25[ ,4:13110], 1, var, na.rm = TRUE)

SM25$rowCv <- apply(SM25[ ,4:13110], 1, (function(x) sd(x, na.rm = TRUE)/mean(x, na.rm = TRUE) * 100)) # Variationskoeffizient

SM25$rowSd <- apply(SM25[ ,4:13110], 1, sd, na.rm = TRUE)

SM25$rowMad <- apply(SM25[ ,4:13110], 1, mad, na.rm = TRUE) # Mittlere absolute Abweichung vom Median

SM25$rowMin <- apply(SM25[ ,4:13110], 1, min, na.rm = TRUE)
SM25$rowMax <- apply(SM25[ ,4:13110], 1, max, na.rm = TRUE)

SM25$rowIqr <- apply(SM25[ ,4:13110], 1, iqr, na.rm = TRUE)

SM25$rowQ1 <- apply(SM25[ ,4:13110], 1, quantile, probs = 0.01, na.rm = TRUE)
SM25$rowQ5 <- apply(SM25[ ,4:13110], 1, quantile, probs = 0.05, na.rm = TRUE)
SM25$rowQ10 <- apply(SM25[ ,4:13110], 1, quantile, probs = 0.1, na.rm = TRUE)
SM25$rowQ25 <- apply(SM25[ ,4:13110], 1, quantile, probs = 0.25, na.rm = TRUE)
SM25$rowQ75 <- apply(SM25[ ,4:13110], 1, quantile, probs = 0.75, na.rm = TRUE)
SM25$rowQ90 <- apply(SM25[ ,4:13110], 1, quantile, probs = 0.9, na.rm = TRUE)
SM25$rowQ95 <- apply(SM25[ ,4:13110], 1, quantile, probs = 0.95, na.rm = TRUE)
SM25$rowQ99 <- apply(SM25[ ,4:13110], 1, quantile, probs = 0.99, na.rm = TRUE)

SM25$rowSK <- apply(SM25[ ,4:13110], 1, (function(x) {
  n <- sum(!is.na(x))
  if(n < 3) return(NA)
  mean_x <- mean(x, na.rm = TRUE)
  sd_x <- sd(x, na.rm = TRUE)
  if(sd_x == 0) return(0)
  sum((x - mean_x)^3, na.rm = TRUE) / (n * sd_x^3)
})) # skewness

SM25$rowKt <- apply(SM25[ ,4:13110], 1, (function(x) {
  n <- sum(!is.na(x))
  if(n < 4) return(NA)
  mean_x <- mean(x, na.rm = TRUE)
  sd_x <- sd(x, na.rm = TRUE)
  if(sd_x == 0) return(0)
  sum((x - mean_x)^4, na.rm = TRUE) / (n * sd_x^4) - 3
})) # kurtosis

SM25$rowEntro <- apply(SM25[ ,4:13110], 1, (function(x) {
  x <- x[!is.na(x)]
  if(length(x) < 2) return(0)
  probs <- table(x) / length(x)
  -sum(probs * log2(probs), na.rm = TRUE)
})) # Entropie (Informationsgehalt)

SM25$rowGini <- apply(SM25[ ,4:13110], 1, (function(x) {
  x <- x[!is.na(x)]
  if(length(x) < 2) return(0)
  n <- length(x)
  sorted <- sort(x)
  cumsum(sorted) / sum(sorted)
  sum((2 * (1:n) - n - 1) * sorted) / (n * sum(sorted))
})) # Konzentration (Gini-Koeffizient)


library(MASS)
install.packages("lm.beta")
library(lm.beta)


names(SM25[,13111:13133])



model_SM25_1 <- lm(Mode ~ rowMean +
                     rowGeoMean +
                     rowHarmMean +
                     rowMed +
                     rowVar +
                     rowCv +
                     rowSd +
                     rowMad +
                     rowMin +
                     rowMax +
                     rowIqr +
                     rowQ1 +
                     rowQ5 +
                     rowQ10 +
                     rowQ25 +
                    # rowQ75 +
                     rowQ90 +
                     rowQ95 +
                     rowQ99 +
                     rowSK +
                     rowKt +
                     rowEntro +
                     rowGini, data = SM25)
summary(model_SM25_1)
summary(lm.beta(model_SM25_1))


model_SM25_2 <- stepAIC(lm(Mode ~ rowMean +
                             rowGeoMean +
                             rowHarmMean +
                             rowMed +
                             rowVar +
                             rowCv +
                             rowSd +
                             rowMad +
                             rowMin +
                             rowMax +
                             rowIqr +
                             rowQ1 +
                             rowQ5 +
                             rowQ10 +
                             rowQ25 +
                             rowQ75 +
                             rowQ90 +
                             rowQ95 +
                             rowQ99 +
                             rowSK +
                             rowKt +
                             rowEntro +
                             rowGini, data = SM25), direction = "both")
summary(model_SM25_2)


SM25$rowMeanQ2 <- (SM25$rowMean)^2
SM25$rowGeoMeanQ2 <- (SM25$rowGeoMean)^2
SM25$rowHarmMeanQ2 <- (SM25$rowHarmMean)^2
SM25$rowMedQ2 <- (SM25$rowMed)^2
SM25$rowVarQ2 <- (SM25$rowVar)^2
SM25$rowCvQ2 <- (SM25$rowCv)^2
SM25$rowSdQ2 <- (SM25$rowSd)^2
SM25$rowMadQ2 <- (SM25$rowMad)^2
SM25$rowMinQ2 <- (SM25$rowMin)^2
SM25$rowMaxQ2 <- (SM25$rowMax)^2
SM25$rowIqrQ2 <- (SM25$rowIqr)^2
SM25$rowQ1Q2 <- (SM25$rowQ1)^2
SM25$rowQ5Q2 <- (SM25$rowQ5)^2
SM25$rowQ10Q2 <- (SM25$rowQ10)^2
SM25$rowQ25Q2 <- (SM25$rowQ25)^2
SM25$rowQ75Q2 <- (SM25$rowQ75)^2
SM25$rowQ90Q2 <- (SM25$rowQ90)^2
SM25$rowQ95Q2 <- (SM25$rowQ95)^2
SM25$rowQ99Q2 <- (SM25$rowQ99)^2
SM25$rowSKQ2 <- (SM25$rowSK)^2
SM25$rowKtQ2 <- (SM25$rowKt)^2
SM25$rowEntroQ2 <- (SM25$rowEntro)^2
SM25$rowGiniQ2 <- (SM25$rowGini)^2 



names(SM25[,13111:13156])

model_SM25_3 <- lm(Mode ~ rowMean +
                     rowGeoMean +
                     rowHarmMean +
                     rowMed +
                     rowVar +
                     rowCv +
                     rowSd +
                     rowMad +
                     rowMin +
                     rowMax +
                     rowIqr +
                     rowQ1 +
                     rowQ5 +
                     rowQ10 +
                     rowQ25 +
                     rowQ75 +
                     rowQ90 +
                     rowQ95 +
                     rowQ99 +
                     rowSK +
                     rowKt +
                     rowEntro +
                     rowGini +
                     rowMeanQ2 +
                     rowGeoMeanQ2 +
                     rowHarmMeanQ2 +
                     rowMedQ2 +
                     rowVarQ2 +
                     rowCvQ2 +
                     rowSdQ2 +
                     rowMadQ2 +
                     rowMinQ2 +
                     rowMaxQ2 +
                     rowIqrQ2 +
                     rowQ1Q2 +
                     rowQ5Q2 +
                     rowQ10Q2 +
                     rowQ25Q2 +
                     rowQ75Q2 +
                     rowQ90Q2 +
                     rowQ95Q2 +
                     rowQ99Q2 +
                     rowSKQ2 +
                     rowKtQ2 +
                     rowEntroQ2 +
                     rowGiniQ2, data = SM25)
summary(model_SM25_3)


model_SM25_4 <- stepAIC(lm(Mode ~ rowMean +
                             rowGeoMean +
                             rowHarmMean +
                             rowMed +
                             rowVar +
                             rowCv +
                             rowSd +
                             rowMad +
                             rowMin +
                             rowMax +
                             rowIqr +
                             rowQ1 +
                             rowQ5 +
                             rowQ10 +
                             rowQ25 +
                             rowQ75 +
                             rowQ90 +
                             rowQ95 +
                             rowQ99 +
                             rowSK +
                             rowKt +
                             rowEntro +
                             rowGini+
                             rowMeanQ2 +
                             rowGeoMeanQ2 +
                             rowHarmMeanQ2 +
                             rowMedQ2 +
                             rowVarQ2 +
                             rowCvQ2 +
                             rowSdQ2 +
                             rowMadQ2 +
                             rowMinQ2 +
                             rowMaxQ2 +
                             rowIqrQ2 +
                             rowQ1Q2 +
                             rowQ5Q2 +
                             rowQ10Q2 +
                             rowQ25Q2 +
                             rowQ75Q2 +
                             rowQ90Q2 +
                             rowQ95Q2 +
                             rowQ99Q2 +
                             rowSKQ2 +
                             rowKtQ2 +
                             rowEntroQ2 +
                             rowGiniQ2, data = SM25), direction = "both")
summary(model_SM25_4)
summary(lm.beta(model_SM25_4))


save(SM25, file = "SM_2025_Kennwerte.RData")


load(file = "SM_2025_Kennwerte.RData")
