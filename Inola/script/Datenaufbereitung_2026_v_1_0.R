
library(haven)
library(dplyr)


setwd("~/Dokumente/=Uni=/=Eigene Lehre=/=WiSe 2025_26=/=B_IMMS_22_WiSe_2025_26=/Datenauswertung_Befragung_B_IMMS_22_WiSe_25_26/Output")

S <- read.csv("data_project_1066069_2026_01_12_Stand_P_Only.csv", sep=";")
W <- read.csv("data_project_1084836_2026_01_12_Walk_P_Only.csv", sep=";")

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

save(SM_2025, file = "SM_2025.RData")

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

SM_2025_Ready_test <- subset(SM_2025_Ready, rowSums(!is.na(SM_2025_Ready[,4:13110])) > 0)
SM_2025_Ready <- SM_2025_Ready_test
rm(SM_2025_Ready_test)

save(SM_2025_Ready, file = "SM_2025_Ready.RData")

SM <- NULL
SM <- SM_2025_Ready

SM$row_mean <- rowMeans(SM[ ,4:13110])
SM$row_mean <- rowMeans(SM[ ,4:13110], na.rm = TRUE)

SM$row_sum <- rowSums(SM[ ,4:13110], na.rm = TRUE)

help(apply)
?apply

SM$row_max <- apply(SM[ ,4:13110], 1, max, na.rm = TRUE)
SM$row_min <- apply(SM[ ,4:13110], 1, min, na.rm = TRUE)

SM$row_sd <- apply(SM[ ,4:13110], 1, sd, na.rm = TRUE)


plot(SM[1, 4:13110])


F1 <- SM[1, 4:13110]
F1 <- F1[!is.na(F1)]
print(F1)
plot(F1)

# Optimierte Version für viele Datenpunkte
library(ggplot2)

# Nur jeden 10. Punkt anzeigen, um Überlastung zu vermeiden
Paradata <- SM[1, 4:13110]
non_na_values <- Paradata[!is.na(Paradata)]
indices <- which(!is.na(Paradata))

# Auswahl nur jedes 10. Punkts für bessere Darstellung
step <- 10
selected_indices <- indices[seq(1, length(indices), step)]
selected_values <- non_na_values[seq(1, length(non_na_values), step)]

df_plot <- data.frame(
  index = selected_indices,
  werte = selected_values
)

p_optimized <- ggplot(df_plot, aes(x = index, y = werte)) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(color = "red", size = 0.8) +
  labs(
    title = "Erster Fall - Werte der Variablen 4:13110",
    subtitle = paste("Anzahl nicht-NA Werte:", length(non_na_values), 
                     "(jeder", step, ". Punkt dargestellt)"),
    x = "Spaltennummer",
    y = "Wert"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray60"),
    axis.title = element_text(size = 12, face = "bold"),
    panel.grid.major = element_line(color = "gray90"),
    panel.grid.minor = element_blank()
  ) +
  scale_x_continuous(breaks = seq(min(selected_indices), max(selected_indices), 
                                  length.out = 10))

ggsave("plot_erster_fall_optimized.png", p_optimized, width = 12, height = 8, dpi = 300)

