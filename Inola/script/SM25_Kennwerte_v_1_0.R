
library(psych)

setwd("~/Dokumente/=Uni=/=Eigene Lehre=/=WiSe 2025_26=/=B_IMMS_22_WiSe_2025_26=/Datenauswertung_Befragung_B_IMMS_22_WiSe_25_26/Output")

load(file = "SM_2025_Ready.RData")


SM25 <- NULL
SM25 <- SM_2025_Ready


SM25$rowMean <- apply(SM25[ ,4:13110], 1, mean, na.rm = TRUE) # Mittelwert

SM25$rowGeoMean <- apply(SM25[ ,4:13110], 1, (function(x) {
  exp(mean(log(x[x > 0]), na.rm = TRUE))
}))  # Geometrisches Mittel

SM25$rowHarmMean <- apply(SM25[ ,4:13110], 1, (function(x) {
  1/mean(1/x[x != 0], na.rm = TRUE) 
})) # Harmonisches Mittel

SM25$rowMed <- apply(SM25[ ,4:13110], 1, median, na.rm = TRUE) # Median

SM25$rowVar <- apply(SM25[ ,4:13110], 1, var, na.rm = TRUE) # Varianz

SM25$rowCv <- apply(SM25[ ,4:13110], 1, (function(x) sd(x, na.rm = TRUE)/mean(x, na.rm = TRUE) * 100)) # Variationskoeffizient

SM25$rowSd <- apply(SM25[ ,4:13110], 1, sd, na.rm = TRUE) # Standard Abweichung

SM25$rowMad <- apply(SM25[ ,4:13110], 1, mad, na.rm = TRUE) # Mittlere absolute Abweichung vom Median

SM25$rowMin <- apply(SM25[ ,4:13110], 1, min, na.rm = TRUE) # Minimum
SM25$rowMax <- apply(SM25[ ,4:13110], 1, max, na.rm = TRUE) # Maximum

SM25$rowIqr <- apply(SM25[ ,4:13110], 1, IQR, na.rm = TRUE) # IQR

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

save(SM25, file = "SM_2025_Kennwerte.RData")

