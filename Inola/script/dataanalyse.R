# ---- Packages ----

install.packages("tidyverse")
install.packages("dplyr")
install.packages("haven")  
install.packages("swirl")
install.packages("ggplot2")
install.packages("foreign")
install.packages("gmodels")

library(tidyverse)
library(dplyr)
library(haven)
library(swirl)
library(ggplot2)
library(foreign)
library(gmodels)
library(knitr)
# ---- Daten ----

rm(data_2)
rm(list=ls())


data <- read.spss("B_IMMS_22_WiSe_2025_26_Stand_Walk_Only_Answers.sav", use.value.labels = T, to.data.frame = T)
data_1 <- read.spss("B_IMMS_22_WiSe_2025_26_Stand_Walk_Only_Answers.sav", use.value.labels = F, to.data.frame = T)
sm <- read.spss("B_IMMS_22_WiSe_2025_26_Stand_Walk_Only_SM_Page_1.sav", use.value.labels = T, to.data.frame = T)


# ---- Deskriptiv ----

table(data_1$v_448, useNA = "ifany")


CrossTable(data_1$Mode, data_1$v_448, prop.c = T, prop.r = T, prop.t = T, prop.chisq = T, chisq = T, expected = T, dnn = c("Mode", "Mensahaeufigkeit")) # Mode 1 = Stand, 2 = Walk


knitr::kable(head(data[,8:12]))

install.packages("questionr")

library(questionr)
questionr::freq(data_1$v_12, cum = TRUE, sort = "dec", total = TRUE)


barplot(table(data_1$var_448, useNA = "ifany"))

install.packages("kableExtra")

library(haven)      # Für das Lesen von .sav-Dateien
library(kableExtra) # Für schöne Tabellen
library(knitr)      # Für kable
library(dplyr) 


var_labels <- attr(data_1, "variable.labels")

# Tabelle für Variable v_448 erstellen
tabelle_v_448 <- data.frame(
  "Variable" = "v_448",
  "Label" = ifelse(is.null(var_labels["v_448"]), "Kein Label verfügbar", var_labels["v_448"]),
  "Typ" = class(data_1$v_448),
  "N" = length(data_1$v_448),
  "Nicht-fehlende Werte" = sum(!is.na(data_1$v_448)),
  "Fehlende Werte" = sum(is.na(data_1$v_448)),
  "Mindestwert" = if(is.numeric(data_1$v_448)) min(data_1$v_448, na.rm = TRUE) else "N/A",
  "Maximalwert" = if(is.numeric(data_1$v_448)) max(data_1$v_448, na.rm = TRUE) else "N/A",
  "Mittelwert" = if(is.numeric(data_1$v_448)) round(mean(data_1$v_448, na.rm = TRUE), 2) else "N/A",
  check.names = FALSE
)

# Tabelle mit kable formatieren
kable(tabelle_v_448, 
      caption = "Übersicht zur Variable v_448",
      align = "lccccccccc",
      booktabs = TRUE) %>%
  kable_styling(full_width = FALSE, 
                bootstrap_options = c("striped", "hover", "condensed")) %>%
  column_spec(1, bold = TRUE)

# Alternative: Häufigkeitstabelle für v_448 (falls es sich um eine kategoriale Variable handelt)
if(!is.numeric(data_1$v_448)) {
  haeufigkeit <- data_1 %>%
    count(v_448, sort = TRUE) %>%
    mutate(
      Prozent = round(n / sum(n) * 100, 2),
      Kumulativ = cumsum(n)
    )
  
  print("Häufigkeitstabelle:")
  kable(haeufigkeit, 
        caption = "Häufigkeitsverteilung von v_448",
        align = "lrrr",
        booktabs = TRUE) %>%
    kable_styling(full_width = FALSE, 
                  bootstrap_options = c("striped", "hover"))
}


# Erstellen eines DataFrames mit Häufigkeiten
haeufigkeit <- data_1 %>%
  count(v_448, sort = TRUE) %>%
  mutate(
    Prozent = round(n / sum(n) * 100, 2),
    Kumulativ = cumsum(n)
  )

# Barplot mit Prozentangaben
ggplot(haeufigkeit, aes(x = reorder(v_448, n), y = n)) +
  geom_bar(stat = "identity", fill = "steelblue", color = "black", alpha = 0.7) +
  geom_text(aes(label = paste0(n, " (", Prozent, "%)")), 
            hjust = -0.1, size = 4) +
  labs(
    title = "Verteilung der Antworten für Variable v_448",
    subtitle = "Häufigkeitsverteilung der Antwortkategorien",
    x = "Antwortkategorien",
    y = "Häufigkeit"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    panel.grid.major.y = element_line(color = "gray90"),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.x = element_blank()
  ) +
  coord_flip()


# Alternative: Horizontaler Barplot
ggplot(haeufigkeit, aes(x = n, y = reorder(v_448, n))) +
  geom_bar(stat = "identity", fill = "coral", color = "black", alpha = 0.7) +
  geom_text(aes(label = paste0(n, " (", Prozent, "%)")), 
            hjust = -0.1, size = 4) +
  labs(
    title = "Verteilung der Antworten für Variable v_448",
    subtitle = "Horizontales Balkendiagramm",
    x = "Häufigkeit",
    y = "Antwortkategorien"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    axis.text = element_text(size = 10)
  )


head(sm$SM)
median(sm)
mean(sm$SM)


# Methode 2: Dynamische Erstellung basierend auf der maximalen Anzahl an Werten
# Zuerst ermitteln wir die maximale Anzahl an Werten pro Zeile
max_values <- sm$SM %>%
  str_split(",") %>%
  map_int(length) %>%
  max()

max_values_sm0 <- sm$SM0 %>%
  str_split(",") %>%
  map_int(length) %>%
  max()

sm0_columns <- paste0("SM_", 1:max_values_sm0)


print(paste("Maximale Anzahl an Werten pro Zeile:", max_values))

# Erstellen der Spaltennamen dynamisch
sm_columns <- paste0("SM_", 1:max_values)

# Trennen in separate Spalten
sm_separate <- sm %>%
  rowwise() %>%
  mutate(id = row_number()) %>%
  ungroup() %>%
  separate(SM, into = sm_columns, sep = ",", convert = TRUE)



sm_long_all <- sm %>%
  rowwise() %>%
  mutate(id = row_number()) %>%
  ungroup() %>%
  separate_rows(SM, sep = ",") %>%
  mutate(SM_Wert = as.numeric(SM)) %>%
  group_by(id) %>%
  mutate(beobachtung_nr = row_number()) %>%
  ungroup() %>%
  select(id, beobachtung_nr, SM_Wert)

sm_wide_all <- sm %>%
  separate(SM, into = SM_col, sep = ",") %>%
  mutate(across(starts_with("SM_"), ~ as.numeric(trimws(.))))

head(sm$lfdn)

# Verwenden Sie ifnd als ID statt row_number()
sm_long_all <- sm %>%
  # Verwenden Sie ifnd als ID statt row_number()
  mutate(id = lfdn) %>%  # Annahme: ifnd ist Ihre ID-Spalte
  ungroup() %>%
  separate_rows(SM, sep = ",") %>%
  mutate(SM_Wert = as.numeric(SM)) %>%
  group_by(id) %>%
  mutate(beobachtung_nr = row_number()) %>%
  ungroup() %>%
  select(id, beobachtung_nr, SM_Wert, Mode)


sm0_trial <- sm %>%
  separate(SM0, c("SM_1":"SM_52"), ",", convert = T)


# Weiter Datensatz: Jede Beobachtung wird zu einer neuen Variable

# Methode 2: Alternative mit explizitem Handling von fehlenden Werten
SM_wide <- sm %>%
  # Trennen der SM-Spalte in separate Spalten
  separate(SM, into = sm_columns, sep = ",", convert = TRUE, remove = FALSE) %>%
  select(lfdn, Mode, SM, starts_with("SM_"))


SM0_wide <- sm %>%
  # Trennen der SM-Spalte in separate Spalten
  separate(SM0, into = sm0_columns, sep = ",", convert = TRUE, remove = FALSE) %>%
  select(lfdn, Mode, SM0, starts_with("SM0_"))


SM0_wide_fixed <- sm %>%
  # Nur Zeilen mit gültigen SM0-Werten
  filter(!is.na(SM0) & SM0 != "" & SM0 != " ") %>%
  # Trennen der Spalte
  separate(SM0, into = sm0_columns, sep = ",", convert = TRUE, remove = FALSE) %>%
  # Auswahl der gewünschten Spalten
  select(lfdn, Mode, SM0, starts_with("SM0_"))



sm_wide <- sm %>%
  # Trennen der SM-Spalte in separate Spalten
  separate(SM, into = sm_columns, sep = ",", convert = TRUE, remove = FALSE) %>%
  # Sicherstellen, dass alle Spalten vorhanden sind
  mutate(across(all_of(sm_columns), ~replace_na(., NA)))

sm0_wide <- sm %>%
  # Trennen der SM-Spalte in separate Spalten
  separate(SM0, into = sm_columns, sep = ",", convert = TRUE, remove = FALSE) %>%
  # Sicherstellen, dass alle Spalten vorhanden sind
  mutate(across(all_of(sm_columns), ~replace_na(., NA)))


sm1_wide <- sm %>%
  # Trennen der SM-Spalte in separate Spalten
  separate(SM1, into = sm_columns, sep = ",", convert = TRUE, remove = FALSE) %>%
  # Sicherstellen, dass alle Spalten vorhanden sind
  mutate(across(all_of(sm_columns), ~replace_na(., NA)))










sm_long_mean <- sm_long_all %>%
  group_by(id) %>%
  mutate(mean_id = mean(SM_Wert, na.rm=T))

sm_long_mode_mean <- sm_long_all %>%
  group_by(Mode) %>%
  mutate(mean_mode = mean(SM_Wert, na.rm=T))

table(sm_long_mean$mean_id, sm_long_mean$id, useNA = "ifany")
table(sm_long_mean$id, sm_long_mean$mean_id)

describe(sm_long_mean$mean_id)


simple_table <- sm_long_mean %>%
  select(id, mean_id)

kable(simple_table,
      caption = "ID und zugehöriger Mittelwert",
      col.names = c("ID", "Mittelwert SM"),
      align = "lc",
      booktabs = TRUE) %>%
  kable_styling(full_width = FALSE,
                bootstrap_options = c("striped", "hover", "condensed")) %>%
  column_spec(1, bold = TRUE, color = "white", background = "darkblue") %>%
  column_spec(2, color = "darkblue", bold = TRUE)

# Speichern der Tabelle als CSV (optional)
# write.csv(simple_table, "mittelwerte_pro_id.csv", row.names = FALSE)

# Zusätzliche Visualisierung
library(ggplot2)




# Berechnung des Mittelwerts pro ID (wenn noch nicht erfolgt)
mean_pro_id <- sm_long_all %>%
  group_by(id) %>%
  summarise(
    Mean_SM = mean(SM_Wert, na.rm = TRUE),
    .groups = 'drop'
  )



# Stellen Sie sicher, dass jede ID nur einmal vorkommt
# (Das sollte bereits der Fall sein, da wir group_by(id) verwenden)

# Erstellung der endgültigen Tabelle mit nur einmal vorkommenden Werten
final_table <- mean_pro_id %>%
  arrange(id) %>%
  select(id, Mean_SM)

# Schön formatierte Tabelle mit kable
kable(final_table,
      caption = "ID und zugehöriger Mittelwert (jede ID nur einmal)",
      col.names = c("ID", "Mittelwert SM"),
      align = "lc",
      booktabs = TRUE) %>%
  kable_styling(full_width = FALSE,
                bootstrap_options = c("striped", "hover", "condensed")) %>%
  column_spec(1, bold = TRUE, color = "white", background = "darkblue") %>%
  column_spec(2, color = "darkblue", bold = TRUE)



sm_long_mean <- sm_long_mean %>%
  mutate(mode_cat = case_when(
    Mode == "Walk" ~ 1,
    Mode == "Stand" ~ 0
  ))


model1 <- lm(sm_long_mean$mode_cat ~ sm_long_mean$mean_id, family = binomial(link=logit))
summary(model1)
exp(coef(model1))
