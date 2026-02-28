# Laden der benötigten Pakete
library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)

setwd("~/Dokumente/=Uni=/=Eigene Lehre=/=WiSe 2025_26=/=B_IMMS_22_WiSe_2025_26=/Datenauswertung_Befragung_B_IMMS_22_WiSe_25_26/Output")

load(file = "SM_2025_Ready.RData")

# Erstellen des Ordners für die Ausgabe (falls nicht vorhanden)
output_dir <- "Plots_SM_2025_Page_Level"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# Umwandlung der SM_2025_Ready in long format und Löschen von NA-Werten
# Wir verwenden eine andere Herangehensweise - direkt die Messwerte als Spalten
SM_2025_Ready_messwerte <- SM_2025_Ready %>%
  select(ID, Mode, Page, 4:13110) %>%  # Nur die relevanten Spalten
  pivot_longer(
    cols = 4:13110,
    names_to = "Messpunkt_Index",  # Nur Index, nicht den Namen
    values_to = "Wert"
  ) %>%
  filter(!is.na(Wert)) %>%  # Löschen von NA-Werten
  mutate(Messpunkt_Index = as.numeric(gsub("X", "", Messpunkt_Index)))  # Konvertierung des Index

# Debug: Überprüfen der SM_2025_Readystruktur
cat("SM_2025_Readystruktur nach Umwandlung:\n")
cat("Anzahl Zeilen:", nrow(SM_2025_Ready_messwerte), "\n")
cat("Anzahl eindeutige Kombinationen ID/Page:", 
    length(unique(paste(SM_2025_Ready_messwerte$ID, SM_2025_Ready_messwerte$Page))), "\n")
cat("BeispielSM_2025_Ready:\n")
print(head(SM_2025_Ready_messwerte))

# Erstellen einer Liste aller eindeutigen Kombinationen aus ID und Page
unique_combinations <- SM_2025_Ready %>%
  select(ID, Page) %>%
  distinct() %>%
  arrange(ID, Page)

# Funktion zum Erstellen und Speichern einer Grafik für eine Kombination aus ID und Page
erstelle_grafik_fuer_kombination <- function(id, page) {
  # Filtern der SM_2025_Ready für die aktuelle Kombination
  kombinations_SM_2025_Ready <- SM_2025_Ready_messwerte %>%
    filter(ID == id & Page == page)
  
  # Holen der zusätzlichen Informationen für diese Kombination
  kombinations_info <- SM_2025_Ready %>%
    filter(ID == id & Page == page) %>%
    select(ID, Mode, Page) %>%
    distinct() %>%
    head(1)
  
  # Prüfen, ob es SM_2025_Ready für diese Kombination gibt
  if (nrow(kombinations_SM_2025_Ready) == 0) {
    cat("Keine SM_2025_Ready gefunden für Kombination ID:", id, ", Page:", page, "\n")
    return()
  }
  
  # Berechnung der statistischen Werte
  mean_wert <- mean(kombinations_SM_2025_Ready$Wert, na.rm = TRUE)
  median_wert <- median(kombinations_SM_2025_Ready$Wert, na.rm = TRUE)
  sd_wert <- sd(kombinations_SM_2025_Ready$Wert, na.rm = TRUE)
  
  # Debug: Informationen über die SM_2025_Ready
  cat("SM_2025_Ready für Kombination ID:", id, ", Page:", page, "\n")
  cat("  - Anzahl Messwerte:", nrow(kombinations_SM_2025_Ready), "\n")
  cat("  - Wertebereich:", min(kombinations_SM_2025_Ready$Wert, na.rm = TRUE), "bis", max(kombinations_SM_2025_Ready$Wert, na.rm = TRUE), "\n")
  cat("  - Mean:", round(mean_wert, 3), "Median:", round(median_wert, 3), "SD:", round(sd_wert, 3), "\n\n")
  
  # Erstellen des Dateinamens
  mode_wert <- kombinations_info$Mode
  dateiname <- paste0(output_dir, "/Messwerte_ID_", sprintf("%04d", id), "_Page_", page, "_Mode_", mode_wert, ".png")
  
  # Erstellen der Grafik - X-Achse als fortlaufende Nummer
  # Korrekte Methode: Erstelle eine Spalte mit laufenden Zahlen
  kombinations_SM_2025_Ready <- kombinations_SM_2025_Ready %>%
    mutate(Messpunkt_Nummer = row_number())
  
  # Festlegen des Y-Achsenbereichs auf 0 bis 10
  y_min <- 0
  y_max <- 10
  
  # Erstellen der Statistik-Linien mit korrekter Formatierung
  mean_linie <- data.frame(x = c(1, nrow(kombinations_SM_2025_Ready)), y = rep(mean_wert, 2), 
                           type = "Mean", color = "red", linetype = "solid")
  median_linie <- data.frame(x = c(1, nrow(kombinations_SM_2025_Ready)), y = rep(median_wert, 2), 
                             type = "Median", color = "blue", linetype = "dashed")
  sd_linie <- data.frame(x = c(1, nrow(kombinations_SM_2025_Ready)), y = rep(mean_wert + sd_wert, 2), 
                         type = "Mean+SD", color = "green", linetype = "dotdash")
  
  # Kombiniere alle Linien
  stat_lines <- rbind(mean_linie, median_linie, sd_linie)
  
  # Erstellen der Grafik
  p <- ggplot(kombinations_SM_2025_Ready, aes(x = Messpunkt_Nummer, y = Wert)) +
    geom_line(alpha = 0.8, size = 1, color = "steelblue") +
    geom_point(alpha = 0.6, size = 0.5, color = "steelblue") +
    # Hinzufügen der statistischen Linien
    geom_line(data = stat_lines, aes(x = x, y = y, color = type, linetype = type), size = 1, alpha = 0.8) +
    scale_color_manual(values = c("Mean" = "red", "Median" = "blue", "Mean+SD" = "green")) +
    scale_linetype_manual(values = c("Mean" = "solid", "Median" = "dashed", "Mean+SD" = "dotdash")) +
    labs(
      title = paste("Messwerte - Fall ID:", sprintf("%04d", id)),
      subtitle = paste("Page:", page, "| Mode:", mode_wert, "| Messpunkte:", nrow(kombinations_SM_2025_Ready)),
      x = "Messpunkt (Index)",
      y = "Messwert",
      color = "Statistik",
      linetype = "Statistik"
    ) +
    ylim(y_min, y_max) +  # Festlegen des Y-Achsenbereichs auf 0 bis 10
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      plot.margin = margin(10, 15, 10, 10),
      legend.position = "bottom",
      legend.text = element_text(size = 10),
      legend.title = element_text(size = 12, face = "bold")
    )
  
  # Speichern der Grafik
  ggsave(filename = dateiname, plot = p, width = 12, height = 8, dpi = 300, bg = "white")
  
  cat("Grafik für Kombination ID:", id, ", Page:", page, "gespeichert unter:", dateiname, "\n")
  cat("  - Anzahl Messwerte:", nrow(kombinations_SM_2025_Ready), "\n")
  cat("  - Mean:", round(mean_wert, 3), "Median:", round(median_wert, 3), "SD:", round(sd_wert, 3), "\n\n")
}

# Alternative Methode ohne map2 - direkte Schleife
cat("Starte Erstellung der Grafiken...\n")
cat("Erstelle Grafiken für", nrow(unique_combinations), "Kombinationen aus ID und Page\n\n")

# Verwende eine for-Schleife statt map2, um den Fehler zu vermeiden
for (i in 1:nrow(unique_combinations)) {
  id <- unique_combinations$ID[i]
  page <- unique_combinations$Page[i]
  erstelle_grafik_fuer_kombination(id, page)
}

# Zusammenfassung
cat("=== Zusammenfassung ===\n")
cat("Erstellte Grafiken:", nrow(unique_combinations), "\n")
cat("Speicherort:", output_dir, "\n")

# Optional: Anzeige der erstellten Dateien
cat("\nErste few erstellte Dateien:\n")
files <- list.files(output_dir, pattern = "\\.png$", full.names = FALSE)
if (length(files) > 0) {
  for (i in 1:min(5, length(files))) {
    cat("- ", files[i], "\n")
  }
  if (length(files) > 5) {
    cat("- ... und", length(files) - 5, "weitere Dateien\n")
  }
}

# Alternative: Testgrafik für eine spezifische Kombination
cat("\n=== Test für eine Beispielkombination ===\n")
if (nrow(unique_combinations) > 0) {
  test_id <- unique_combinations$ID[1]
  test_page <- unique_combinations$Page[1]
  
  test_SM_2025_Ready <- SM_2025_Ready_messwerte %>%
    filter(ID == test_id & Page == test_page)
  
  if (nrow(test_SM_2025_Ready) > 0) {
    cat("SM_2025_Ready für ID:", test_id, ", Page:", test_page, "\n")
    cat("Anzahl Messwerte:", nrow(test_SM_2025_Ready), "\n")
    
    # Testgrafik mit korrekter Methode
    test_SM_2025_Ready <- test_SM_2025_Ready %>%
      mutate(Messpunkt_Nummer = row_number())
    
    # Berechnung der statistischen Werte für Test
    mean_wert <- mean(test_SM_2025_Ready$Wert, na.rm = TRUE)
    median_wert <- median(test_SM_2025_Ready$Wert, na.rm = TRUE)
    sd_wert <- sd(test_SM_2025_Ready$Wert, na.rm = TRUE)
    
    # Erstellen der Statistik-Linien für Test
    mean_linie <- data.frame(x = c(1, nrow(test_SM_2025_Ready)), y = rep(mean_wert, 2), 
                             type = "Mean", color = "red", linetype = "solid")
    median_linie <- data.frame(x = c(1, nrow(test_SM_2025_Ready)), y = rep(median_wert, 2), 
                               type = "Median", color = "blue", linetype = "dashed")
    sd_linie <- data.frame(x = c(1, nrow(test_SM_2025_Ready)), y = rep(mean_wert + sd_wert, 2), 
                           type = "Mean+SD", color = "green", linetype = "dotdash")
    
    # Kombiniere alle Linien
    stat_lines <- rbind(mean_linie, median_linie, sd_linie)
    
    test_plot <- ggplot(test_SM_2025_Ready, aes(x = Messpunkt_Nummer, y = Wert)) +
      geom_line(alpha = 0.8, size = 1, color = "steelblue") +
      geom_point(alpha = 0.6, size = 0.5, color = "steelblue") +
      # Hinzufügen der statistischen Linien
      geom_line(data = stat_lines, aes(x = x, y = y, color = type, linetype = type), size = 1, alpha = 0.8) +
      scale_color_manual(values = c("Mean" = "red", "Median" = "blue", "Mean+SD" = "green")) +
      scale_linetype_manual(values = c("Mean" = "solid", "Median" = "dashed", "Mean+SD" = "dotdash")) +
      labs(title = paste("TEST - Messwerte - ID:", test_id, "Page:", test_page),
           x = "Messpunkt (Index)", y = "Messwert", color = "Statistik", linetype = "Statistik") +
      ylim(0, 10) +  # Festlegen des Y-Achsenbereichs auf 0 bis 10
      theme_minimal() +
      theme(
        legend.position = "bottom",
        legend.text = element_text(size = 10),
        legend.title = element_text(size = 12, face = "bold")
      )
    
    print(test_plot)
  }
}