
install.packages("MASS")
install.packages("lm.beta")
library(MASS)
library(lm.beta)

setwd("~/Dokumente/=Uni=/=Eigene Lehre=/=WiSe 2025_26=/=B_IMMS_22_WiSe_2025_26=/Datenauswertung_Befragung_B_IMMS_22_WiSe_25_26/Output")

load(file = "SM_2025_Kennwerte.RData")


names(SM25[,13111:13156])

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

