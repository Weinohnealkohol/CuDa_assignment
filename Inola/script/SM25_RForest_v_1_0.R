
### Random Forest - IRIS
########################

# Install and load the randomForest package
#install.packages("randomForest")
library(randomForest)

# Load the iris dataset
data(iris)
iris

# Train a Random Forest model
set.seed(42) # for reproducibility
rf_model <- randomForest(Species ~ ., data = iris, ntree = 100)

# Print model summary
print(rf_model)

# Predict using the model
predictions <- predict(rf_model, iris)
table(predictions, iris$Species)

#Evaluate variable importance
importance(rf_model)
varImpPlot(rf_model)


### Random Forest - SM25
########################

setwd("~/Dokumente/=Uni=/=Eigene Lehre=/=WiSe 2025_26=/=B_IMMS_22_WiSe_2025_26=/Datenauswertung_Befragung_B_IMMS_22_WiSe_25_26/Output")
load(file = "SM_2025_Kennwerte.RData")

SM25_K <- names(SM25)[grepl("row", names(SM25))]
print(SM25_K)  

SM25_K <- c("Mode", SM25_K)
SM25_MK <- SM25[, SM25_K]

rm(SM25, SM25_K)


# Make dependent variable as a factor (categorical)
SM25_MK$Mode <- as.factor(ifelse(SM25_MK$Mode==1,"Stand","Walk"))

# Trainings- und Testdaten (70/30 Split)
set.seed(42)
index <- sample(1:nrow(SM25_MK), 0.7 * nrow(SM25_MK))
train_data <- SM25_MK[index, ]
test_data  <- SM25_MK[-index, ]

# Random-Forest-Modell trainieren
rf_model1 <- randomForest(
  Mode ~ .,              # Zielvariable ~ Prädiktoren
  data = train_data,     # Daten
  ntree = 500,           # Anzahl Bäume
  mtry = 2,              # Anzahl Variablen pro Split
  replace = TRUE,        # Stichprobenauswahl mit oder ohne Zurücklegen
  importance = TRUE
)

# Modell anzeigen
print(rf_model1)



# Ermitteln der optimalen mtry
set.seed(4242)
oob.values <- NA
for(i in 1:40){
  temp.model <- randomForest(Mode ~ ., data = train_data, mtry = i, ntree = 500)
  oob.values[i] <- temp.model$err.rate[nrow(temp.model$err.rate),1]
}
oob.values
which.min(oob.values)

# Random-Forest-Modell trainieren
set.seed(42)
rf_model2 <- randomForest(
  Mode ~ .,              # Zielvariable ~ Prädiktoren
  data = train_data,     # Daten
  ntree = 500,           # Anzahl Bäume
  mtry = 13,             # Anzahl Variablen pro Split
  replace = TRUE,        # Stichprobenauswahl mit oder ohne Zurücklegen
  importance = TRUE
)

# Modell anzeigen
print(rf_model2)



set.seed(42)
oob.err.data <- data.frame(
  Trees = rep(1:nrow(rf_model2$err.rate), 3), 
  Type = rep(c("OOB","Stand","Walk"), each = nrow(rf_model2$err.rate)),
  Error = c(rf_model2$err.rate[,"OOB"], rf_model2$err.rate[,"Stand"], rf_model2$err.rate[,"Walk"]))

ggplot(data = oob.err.data, aes(x = Trees, y= Error)) + geom_line(aes(color = Type))


oob.err.data
table(oob.err.data$Type)

oob.err.data.stand <- subset(oob.err.data, oob.err.data$Type=="Stand")
oob.err.data.stand$Trees[which.min(oob.err.data.stand$Error)]

oob.err.data.oob <- subset(oob.err.data, oob.err.data$Type=="OOB")
oob.err.data.oob$Trees[which.min(oob.err.data.oob$Error)]

oob.err.data.walk <- subset(oob.err.data, oob.err.data$Type=="Walk")
oob.err.data.walk$Trees[which.min(oob.err.data.walk$Error)]


# Random-Forest-Modell trainieren
set.seed(42)
rf_model3 <- randomForest(
  Mode ~ .,              # Zielvariable ~ Prädiktoren
  data = train_data,     # Daten
  ntree = 59,            # Optimale Anzahl Bäume OOB
  mtry = 13,             # Anzahl Variablen pro Split
  replace = TRUE,        # Stichprobenauswahl mit oder ohne Zurücklegen
  importance = TRUE
)

# Modell anzeigen
print(rf_model3)


# Vorhersage auf Testdaten
predictions1 <- predict(rf_model1, test_data)
# Konfusionsmatrix
confusion_matrix1 <- table(
  Vorhersage = predictions1,
  Testdaten = test_data$Mode
)
print(confusion_matrix1)
# Genauigkeit berechnen
accuracy1 <- sum(diag(confusion_matrix1)) / sum(confusion_matrix1)
cat("Accuracy rf_model1:", accuracy1, "\n")

# Vorhersage auf Testdaten
predictions2 <- predict(rf_model2, test_data)
# Konfusionsmatrix
confusion_matrix2 <- table(
  Vorhersage = predictions2,
  Testdaten = test_data$Mode
)
print(confusion_matrix2)
# Genauigkeit berechnen
accuracy2 <- sum(diag(confusion_matrix2)) / sum(confusion_matrix2)
cat("Accuracy rf_model2:", accuracy2, "\n")


# Vorhersage auf Testdaten
predictions3 <- predict(rf_model3, test_data)
# Konfusionsmatrix
confusion_matrix3 <- table(
  Vorhersage = predictions3,
  Testdaten = test_data$Mode
)
print(confusion_matrix3)
# Genauigkeit berechnen
accuracy3 <- sum(diag(confusion_matrix3)) / sum(confusion_matrix3)
cat("Accuracy rf_model3:", accuracy3, "\n")

print(confusion_matrix1)
cat("Accuracy rf_model1:", accuracy1, "\n")

print(confusion_matrix2)
cat("Accuracy rf_model2:", accuracy2, "\n")

print(confusion_matrix3)
cat("Accuracy rf_model3:", accuracy3, "\n")


# Wichtigkeit der Variablen
importance(rf_model3)
varImpPlot(rf_model3)


