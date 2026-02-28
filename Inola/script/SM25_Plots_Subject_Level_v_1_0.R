# Laden der benötigten Pakete
library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)

setwd("~/Dokumente/=Uni=/=Eigene Lehre=/=WiSe 2017_26=/=B_IMMS_22_WiSe_2017_26=/Datenauswertung_Befragung_B_IMMS_22_WiSe_25_26/Output")

load(file = "SM_2017_Ready.RData")

# Erstellen des Ordners für die Ausgabe (falls nicht vorhanden)
output_dir <- "Plots_SM_2017_Subject_Level"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# Umwandlung der SM_2017_Ready in long format und Löschen von NA-Werten
SM_2017_Ready_messwerte <- SM_2017_Ready %>%
  select(ID, Mode, Page, 4:13110) %>%  # Nur die relevanten Spalten
  pivot_longer(
    cols = 4:13110,
    names_to = "Messpunkt_Index",  # Nur Index, nicht den Namen
    values_to = "Wert"
  ) %>%
  filter(!is.na(Wert)) %>%  # Löschen von NA-Werten
  mutate(Messpunkt_Index = as.numeric(gsub("X", "", Messpunkt_Index)))  # Konvertierung des Index

# Erstellen einer Liste aller eindeutigen IDs
unique_ids <- sort(unique(SM_2017_Ready$ID))

# Funktion zum Erstellen und Speichern einer Grafik für eine ID mit allen Pages
erstelle_grafik_fuer_id <- function(id) {
  # Filtern der SM_2017_Ready für die aktuelle ID
  id_SM_2017_Ready <- SM_2017_Ready_messwerte %>%
    filter(ID == id)
  
  # Holen der zusätzlichen Informationen für diese ID (erste Zeile reicht)
  id_info <- SM_2017_Ready %>%
    filter(ID == id) %>%
    select(ID, Mode, Page) %>%
    distinct() %>%
    head(1)
  
  # Prüfen, ob es SM_2017_Ready für diese ID gibt
  if (nrow(id_SM_2017_Ready) == 0) {
    cat("Keine SM_2017_Ready gefunden für ID:", id, "\n")
    return()
  }
  
  # Sortiere die SM_2017_Ready nach Page, um sie in aufsteigender Reihenfolge darzustellen
  pages_sorted <- sort(unique(id_SM_2017_Ready$Page))
  
  # Erstellen des Dateinamens
  dateiname <- paste0(output_dir, "/Messwerte_ID_", sprintf("%04d", id), ".png")
  
  # Erstellen der Grafik - alle Messwerte in einer Linie mit unterschiedlichen Farben je Page
  # Wir erstellen eine fortlaufende X-Achse über alle Pages hinweg
  id_SM_2017_Ready_ordered <- id_SM_2017_Ready %>%
    arrange(Page, Messpunkt_Index) %>%
    mutate(
      Gesamt_Messpunkt = row_number(),
      Page_Farbe = factor(Page)
    )
  
  # Erstelle die Grafik
  p <- ggplot(id_SM_2017_Ready_ordered, aes(x = Gesamt_Messpunkt, y = Wert, color = Page_Farbe)) +
    geom_line(alpha = 0.8, size = 1) +
    geom_point(alpha = 0.6, size = 0.5) +
    # Hinzufügen der statistischen Linien für die gesamte ID
    geom_hline(yintercept = mean(id_SM_2017_Ready$Wert, na.rm = TRUE), 
               color = "red", linetype = "solid", size = 1, alpha = 0.8) +
    geom_hline(yintercept = median(id_SM_2017_Ready$Wert, na.rm = TRUE), 
               color = "blue", linetype = "dashed", size = 1, alpha = 0.8) +
    geom_hline(yintercept = mean(id_SM_2017_Ready$Wert, na.rm = TRUE) + sd(id_SM_2017_Ready$Wert, na.rm = TRUE), 
               color = "green", linetype = "dotdash", size = 1, alpha = 0.8) +
    labs(
      title = paste("Messwerte - Fall ID:", sprintf("%04d", id)),
      subtitle = paste("Anzahl Pages:", length(pages_sorted), "| Gesamt Messpunkte:", nrow(id_SM_2017_Ready)),
      x = "Gesamter Messpunkt (Index über alle Pages)",
      y = "Messwert",
      color = "Page"
    ) +
    ylim(0, 10) +  # Festlegen des Y-Achsenbereichs auf 0 bis 10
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
  
  cat("Grafik für ID:", id, "gespeichert unter:", dateiname, "\n")
  cat("  - Anzahl Pages:", length(pages_sorted), "\n")
  cat("  - Gesamt Messpunkte:", nrow(id_SM_2017_Ready), "\n")
  cat("  - Pages in Reihenfolge:", paste(pages_sorted, collapse = ", "), "\n\n")
}

# Erstellen aller Grafiken für jede ID (eine Grafik pro ID mit allen Pages)
cat("Starte Erstellung der Grafiken pro ID...\n")
cat("Erstelle Grafiken für", length(unique_ids), "IDs\n\n")

# Für jede ID eine Grafik mit allen Pages
for (id in unique_ids) {
  # Erstelle eine Grafik pro ID mit allen Pages
  id_SM_2017_Ready <- SM_2017_Ready_messwerte %>%
    filter(ID == id)
  
  if (nrow(id_SM_2017_Ready) > 0) {
    # Erstelle die Grafik
    erstelle_grafik_fuer_id(id)
  }
}

# Zusammenfassung
cat("=== Zusammenfassung ===\n")
cat("Erstellte Grafiken:", length(unique_ids), "\n")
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

# Alternative: Testgrafik für eine spezifische ID
cat("\n=== Test für eine Beispiel-ID ===\n")
if (length(unique_ids) > 0) {
  test_id <- unique_ids[1]
  
  test_SM_2017_Ready <- SM_2017_Ready_messwerte %>%
    filter(ID == test_id)
  
  if (nrow(test_SM_2017_Ready) > 0) {
    cat("TestSM_2017_Ready für ID:", test_id, "\n")
    cat("Anzahl Messwerte:", nrow(test_SM_2017_Ready), "\n")
    cat("Anzahl Pages:", length(unique(test_SM_2017_Ready$Page)), "\n")
    
    # Testgrafik
    test_SM_2017_Ready_ordered <- test_SM_2017_Ready %>%
      arrange(Page, Messpunkt_Index) %>%
      mutate(
        Gesamt_Messpunkt = row_number(),
        Page_Farbe = factor(Page)
      )
    
    test_plot <- ggplot(test_SM_2017_Ready_ordered, aes(x = Gesamt_Messpunkt, y = Wert, color = Page_Farbe)) +
      geom_line(alpha = 0.8, size = 1) +
      geom_point(alpha = 0.6, size = 0.5) +
      geom_hline(yintercept = mean(test_SM_2017_Ready$Wert, na.rm = TRUE), 
                 color = "red", linetype = "solid", size = 1, alpha = 0.8) +
      geom_hline(yintercept = median(test_SM_2017_Ready$Wert, na.rm = TRUE), 
                 color = "blue", linetype = "dashed", size = 1, alpha = 0.8) +
      geom_hline(yintercept = mean(test_SM_2017_Ready$Wert, na.rm = TRUE) + sd(test_SM_2017_Ready$Wert, na.rm = TRUE), 
                 color = "green", linetype = "dotdash", size = 1, alpha = 0.8) +
      labs(title = paste("TEST - Messwerte - ID:", test_id),
           x = "Gesamter Messpunkt (Index über alle Pages)", y = "Messwert", color = "Page") +
      ylim(0, 10) +
      theme_minimal() +
      theme(legend.position = "bottom")
    
    print(test_plot)
  }
}