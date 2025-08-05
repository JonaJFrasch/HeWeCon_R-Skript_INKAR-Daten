
################################################################################################
#
# HeWeCon - Health Effects of Weather Conditions
#
# HeWeCon_R-Skript_INKAR-Daten_2025-08-05
#
# Verfasst durch: 
#     Adrian Bagnecki
#     Jona Frasch
# 
################################################################################################



#-----------------------------------------------------------------------------------------------------#
#
# VOREINSTELLUNGEN
#
# !!! BITTE ANPASSEN !!!
#
#-----------------------------------------------------------------------------------------------------#


# !! START UND END-JAHR SETZEN !!
# Hier das Start- und Endjahr des Beobachtungszeitraum angeben, sodass mindestens diese Jahre imputiert werden
beobZR_jahr_beginn <- 2013
beobZR_jahr_ende <- 2022


# !! STAMM-PFAD ALS WORK-DIRECTORY SETZEN FALLS NICHT INNERHALB VON PROJEKT BEARBEITET !!
# dir_pfad_stamm <- "U:/_IGV/03_SHK/Mitarbeiter_innen/Bagnecki/HeWeCon/Inkar-Projekt/"
# dir_pfad_stamm <- "S:/03_SHK/Mitarbeiter_innen/Bagnecki/HeWeCon/Inkar-Projekt"
# dir_pfad_stamm <- "C:/Users/jfras/Downloads/INKAR"

# setwd(dir_pfad_stamm)

# !! PFAD ZU DATEI-ABLAGEORT !!
# path_data <- "S:/02_Institut/Projekte/2023_HeWeCon/06_Studiendokumentation/02_verwendete_Orginaldaten/data_INKAR"

#-----------------------------------------------------------------------------------------------------#
#
# SET-UP
#
#-----------------------------------------------------------------------------------------------------#


# PAKETE LADEN
library(tidyverse)
library(readxl)
library(writexl)
library(xlsx)
library(plyr)
library(sf)
library(gtable)
library(grid)
library(gridExtra)



 

# VORBEREITUNG EINES DATAFRAMES DER DIE MINDESTENS ZU BEOBACHTENDEN JAHRE ENTHÄLT

beobachtungszeitraum <- as.data.frame(list(c(beobZR_jahr_beginn:beobZR_jahr_ende))) %>% dplyr::rename("Jahr"=1)



#Vorbereiten der Geodaten für die spätere Kartendarstellung

#Pfad zum Shapefile
shapefile_pfad <- paste0("vg1000_12-31.utm32s.shape.ebenen/vg1000_ebenen_1231/VG1000_KRS.shp")

shp_landkreise <- st_read(shapefile_pfad, quiet = TRUE) %>% 
  dplyr::filter(GF!=2) %>%
  dplyr::select(any_of(c("AGS")))


set.seed(28072025)
AGS_sample <- as.data.frame(shp_landkreise) %>% dplyr::select(AGS) %>% dplyr::mutate(BL=substr(AGS, 1, 2)) %>% dplyr::group_by(BL) %>% sample_n(1) %>% pull(AGS)

# ABSPEICHERN DER AGS, DEFINITION VON BENÖTIGTEN DATENZEITRÄUMEN FÜR JEDEN KREIS
df_county_year <- as.data.frame(shp_landkreise) %>% dplyr::select(AGS) %>% dplyr::distinct(AGS) %>% cross_join(beobachtungszeitraum)
county_ids <- as.data.frame(shp_landkreise) %>% pull(AGS)


# LISTE DER LABELS DER INKAR-KATEGORIEN (keine offiziellen, nur zur internen Bezugnahme)
list_inkar_kategorien <- c("Gesundheitsversorgung", 
                           "Sozioökonomie", 
                           "Demographie", 
                           "Siedlungsstruktur")

#-----------------------------------------------------------------------------------------------------#
#
# FUNKTIONEN
#
#-----------------------------------------------------------------------------------------------------#


#-----------------------------------------------------------------------------------------------------#
# FUNKTION: FUN_einlesen
#-----------------------------------------------------------------------------------------------------#
#
# Funktion zum Einlesen der Daten

FUN_einlesen <- function(label_kategorie){
  
  list_varlabel <- sapply(get(paste0("list_varlabel_", label_kategorie), envir=.GlobalEnv), "[[", 1)
  
  ### IMPORT DER DATEIN UND TRANSFORMATION & BEREINIGUNG DER TABELLEN ###
  inkar_long_out <- llply(list_varlabel, function(varlabel){
    
    # DATENIMPORT
    inkar_table_in <-  read.table(paste0("INKAR_", label_kategorie, "/", varlabel, ".csv"), 
                                  header=TRUE, 
                                  sep = ";", 
                                  stringsAsFactors = FALSE, 
                                  encoding = "UTF-8", 
                                  dec = ",",
                                  na.strings = c("", "NA")) %>%
      dplyr::mutate(AGS=str_pad(Kennziffer, 5, pad = "0")) %>% 
      dplyr::select(-any_of(c("Kennziffer")))
    
    # VEREINHEITLICHUNG DER DEZIMALTRENNZEICHEN
    # n_cases_with_commas <- apply(apply(inkar_table_in, 2, stringr::str_detect, pattern = ","), 2, sum) 
    # names_cases_with_commas <- names(n_cases_with_commas[n_cases_with_commas > 0])
    # names_cases_with_commas <- names_cases_with_commas[3:length(names_cases_with_commas)]
    
    # FORMATIERUNG NUMERISCHER VARIABLEN ALS NUMERISCH
    location_columns <- c("AGS", "Raumeinheit", "Aggregat")
    numeric_columns <- colnames(inkar_table_in)[!names(inkar_table_in) %in% location_columns]
    
    all_character_vars <- colnames(inkar_table_in)[sapply(inkar_table_in, is.character)]
    ischaracter_shouldbenumeric <- all_character_vars[!all_character_vars %in% c("Raumeinheit", "Aggregat", "AGS")]
    
    
    # ÄNDERN DER VARIABLEN-NAMEN ZU JAHR
    colnames(inkar_table_in)[colnames(inkar_table_in) %in% numeric_columns] <- paste0("y_", inkar_table_in[1 ,numeric_columns])
    
    # TRANSFORMATION DER TABLLE ZU LONG-FORMAT (EINE SPALTE JE JAHR + EINE ZEILE JE KREIS --> EINE ZEILE JE JAHR UND JE KREIS)
    inkar_table_interm <- inkar_table_in %>% 
      dplyr::filter(!row_number() == 1) %>%
      pivot_longer(cols=starts_with("y_"), names_to="Jahr", values_to=varlabel, names_prefix="y_") %>% 
      dplyr::mutate(Jahr=as.numeric(Jahr)) 
    
    if(class(inkar_table_interm %>% pull(any_of(varlabel)))=="character"){
      inkar_table_out <- inkar_table_interm %>% 
        dplyr::mutate(across(any_of(varlabel), ~ str_remove_all(.x, "\\."))) %>%
        dplyr::mutate(across(any_of(varlabel), ~ str_replace(.x, ",", "."))) %>%
        dplyr::mutate(across(any_of(varlabel), ~ gsub("[^0-9\\.\\-]", "", .x))) %>%
        dplyr::mutate(across(any_of(varlabel), ~ as.numeric(.x)))
    } else {
      inkar_table_out <- inkar_table_interm
    }
    
    return(inkar_table_out)
    
  }) %>% join_all(type="full", by=c("AGS", "Raumeinheit", "Aggregat", "Jahr")) # Zusammenführen der Tabelle verschiedener Variablen
  
  
  # Schreiben von data_out_aggr in das globale Environment
  assign(paste0("data_long_nichtimputiert_", label_kategorie), inkar_long_out, envir=.GlobalEnv)
  
  # DESKRIPTIVE STATISTIKEN 
  validierung_mean_eingelesen <- inkar_long_out %>% dplyr::group_by(Jahr) %>% dplyr::summarise(across(any_of(list_varlabel), ~ mean(.)))  
  # assign(paste0("validierung_mean_eingelesen_", label_kategorie), validierung_mean_eingelesen, envir=.GlobalEnv)
  
  return(validierung_mean_eingelesen)
  
}


#-----------------------------------------------------------------------------------------------------#
# FUNKTION: FUN_imputieren
#-----------------------------------------------------------------------------------------------------#
#
# Funktion zum Imputieren der Daten

FUN_imputieren <- function(label_kategorie){
  
  # AUFRUFEN DER LISTEN UND TABELLEN
  list_varlabel <- sapply(get(paste0("list_varlabel_", label_kategorie), envir=.GlobalEnv), "[[", 1)
  county_ids <- get("county_ids", envir=.GlobalEnv)
  df_county_year <- get("df_county_year", envir=.GlobalEnv)
  inkar_long_interm <- get(paste0("data_long_nichtimputiert_", label_kategorie), envir=.GlobalEnv) %>% 
    full_join(df_county_year, by=join_by(AGS, Jahr)) %>%
    dplyr::mutate(across(any_of("PKW_DICHTE"), ~ if_else(Jahr==2013 & AGS=="07235", NA, .)), # -0.01 Wert in PKW_DICHTE auf fehlend setzen 
                  across(any_of("NATRUNAHE_FLÄCHE"), ~ if_else(Jahr==2016 & NATRUNAHE_FLÄCHE==0, NA, .)) # 0-Werte aus dem Jahr 2016 in NATRUNAHE_FLÄCHE auf fehlend setzen, weil diese in der Original-Tabelle eigentlich fehlen
    ) %>%
    dplyr::mutate(across(all_of(list_varlabel), ~ ifelse(is.na(.), 1, 0), .names = "imputiert_{.col}"))   # Indikator-Variable einfügen, die je Variable anzeigt, welche Werte später imputiert werden
  
  ### IMPUTIEREN DER FEHLENDEN-WERTE IN DEN INKAR-VARIABLEN ###
  data_long_imputiert <- ldply(county_ids, function(county_id){
    
    llply(list_varlabel, function(varlabel){
      
      var_imputiert <- paste0("imputiert_", varlabel) # abspeichern des Variablennamens der Imputiert-Indikatorvariable zur späteren Verwendung
      
      # Erstellen einer Zwischentabelle mit Daten eines Kreise (county_id) und einer INKAR-Variable
      data_interm <- inkar_long_interm %>% dplyr::filter(AGS==county_id) %>%
        dplyr::select(any_of(c("AGS", "Raumeinheit", "Aggregat", "Jahr", varlabel, var_imputiert))) %>%
        dplyr::mutate(Jahr_cen=Jahr-beobZR_jahr_beginn)
      
      # Erstellen zweier Hilfsvektoren mit den Werten der INKAR-Variable (varlabel) und den Werten von Jahr zur Verwendung im linearen Modell
      vector_variable <- data_interm[, varlabel]
      vector_Jahr_cen <- data_interm[, "Jahr_cen"]
      
      # Rechnen eines linearen Modells der INKAR-Variable mit dem Jahr als unabhängige Variable
      model <- lm(vector_variable ~ vector_Jahr_cen)
      
      # Auffüllen (Imputation) der fehlenden Werte der INKAR-Variable mit den Erwartungswerten des linearen Modells
      vector_variable[is.na(vector_variable)] <- predict(model, data_interm)[is.na(vector_variable)]
      
      # Wiedereingliederung des imputierten Hilfsvektors der INKAR-Variable in die Zwischentabelle
      data_interm[, varlabel] <- vector_variable
      
      # Ausgabe der Zwischentabelle
      data_interm
    }) %>% join_all(type="full", by=c("AGS", "Raumeinheit", "Aggregat", "Jahr")) # Zusammenführen (left-join) der Kreis-spezifischen Tabellen der verschiedenen INKAR-Variablen über llply (oben) und join_all
    
  }) %>% # Zusammenführen (untereinander-schreiben) aller Kreis-spezifischen Tabellen mit allen INKAR-Variablen über ldply, wird abgelegt in data_out
    dplyr::mutate(across(any_of(list_varlabel), ~ if_else(.<0, 0, .))) # Imputierte Werte < 0 auf 0 setzen
  
  # Schreiben von data_long_imputiert in das globale Environment
  assign(paste0("data_", label_kategorie), data_long_imputiert, envir=.GlobalEnv)
  
  
  ### AGGREGIEREN DER DATEN ### 
  
  ### KREIS-ÜBERGREIFENDER MITTELWER ### 
  
  data_crosscountymean <- data_long_imputiert %>% 
    dplyr::group_by(Jahr) %>%
    dplyr::summarise(across(any_of(c(list_varlabel, paste0("imputiert_", list_varlabel))), ~mean(.x)))
  
  # Schreiben von data_crosscountymean in das globale Environment
  assign(paste0("data_crosscountymean_", label_kategorie), data_crosscountymean, envir=.GlobalEnv)
  
  # Ermittlung der relativen Veränderung zwischen Start und Endjahr
  data_change <- llply(list_varlabel, function(varlabel){
    
    relchange_label <- paste0(varlabel, "_relchange")
    
    data_long_imputiert %>%
      dplyr::filter(Jahr %in% c(beobZR_jahr_beginn, beobZR_jahr_ende)) %>%
      dplyr::select(any_of(c("AGS", "Raumeinheit", "Aggregat", "Jahr", varlabel))) %>%
      dplyr::rename("Wert"=varlabel) %>%
      pivot_wider(
        names_from = Jahr,
        values_from = Wert,
        names_prefix = "jahr_"
      ) %>%
      mutate(
        relchange = 100 * (get(paste0("jahr_", beobZR_jahr_ende)) - get(paste0("jahr_", beobZR_jahr_beginn))) /
          get(paste0("jahr_", beobZR_jahr_beginn))
      ) %>% 
      # mutate(
      #   relchange = if (modus == "prozentpunkte") {
      #     get(paste0("jahr_", beobZR_jahr_ende)) - get(paste0("jahr_", beobZR_jahr_beginn))
      #     } else {
      #     100 * (get(paste0("jahr_", beobZR_jahr_ende)) - get(paste0("jahr_", beobZR_jahr_beginn))) /
      #     get(paste0("jahr_", beobZR_jahr_beginn))
      #   }
      # ) %>% 
      dplyr::rename_with(~paste0(varlabel, "_", .x), .cols=any_of("relchange")) %>%
      dplyr::select(-any_of(c(paste0("jahr_", beobZR_jahr_beginn), paste0("jahr_", beobZR_jahr_ende))))
  }) %>% join_all(type="full", by=c("AGS", "Raumeinheit", "Aggregat"))
  
  # Ermittlung der durchschnittswerte je Kreis
  data_mean <- data_long_imputiert %>%
    dplyr::group_by(AGS) %>%
    dplyr::summarise(across(any_of(list_varlabel), ~mean(.))) %>%
    rename_with( ~paste0(.x, "_mean"), .cols=any_of(list_varlabel))
  
  # Zusammenführen von data_change und data_mean und anfügen an die Kartendaten
  shp_out_aggr <- data_change %>% 
    full_join(data_mean, by=join_by(AGS)) %>%
    left_join(shp_landkreise, .x, by = "AGS") %>%
    st_as_sf()
  
  # Schreiben von data_out_aggr in das globale Environment
  assign(paste0("shp_aggr_", label_kategorie), shp_out_aggr, envir=.GlobalEnv)
  
  
  ### SCHREIBEN EINIGER KENNZAHLEN UND INFORMATIONEN IN DAS LOG ###
  print("********************************************************************************************")
  print(paste("ÜBERSICHT EINGELESENE UND IMPUTIERTE INKAR-VARIABLEN:", str_to_upper(label_kategorie)))
  print("********************************************************************************************")
  
  # VARIABLEN 
  print("Eingelesene Variablen:")
  print(list_varlabel)
  
  # ANZAHL BEOBACHTETER JAHRE
  ndistinct_Jahr <- n_distinct(data_long_imputiert$Jahr)
  distinct_Jahr <- unique(data_long_imputiert$Jahr)
  
  print(paste("Anzahl beobachteter Jahre:", ndistinct_Jahr))
  print("Beobachtete Jahre:")
  print(sort(distinct_Jahr))
  
  # ANZAHL BEOBACHTETER KREISE
  ndistinct_AGS <- n_distinct(data_long_imputiert$AGS)
  
  print(paste("Anzahl beobachteter Kreise:", ndistinct_AGS))
  
  # PRÜFEN, OB FÜR JEDEN KREIS JEDES JAHR EINE BEOBACHTUNG HAT
  check_allcountiesallyears <- nrow(data_long_imputiert)==ndistinct_Jahr*ndistinct_AGS
  
  print(paste("Jeder Kreis hat für jeses Jahr eine Beobachtung:", check_allcountiesallyears))
  
  # ANZAHL FEHLENDER WERTE IN DEN EINGLESENEN TABELLEN NACH JAHR
  print("Fehlende Werte in den eingelesenen INKAR-Variablen je Jahr:")
  print(inkar_long_interm %>% dplyr::group_by(Jahr) %>% dplyr::summarise(n=length(Jahr), across(any_of(list_varlabel), ~ sum(is.na(.)))))  
  # PRÜFEN, OB NOCH FEHLENDE WERTE FORTBESTEHEN
  print("Fehlende Werte in der imputierten INKAR-Variablen:")
  print(data_long_imputiert %>% dplyr::summarise(across(any_of(list_varlabel), ~ sum(is.na(.)))))
  # DESKRIPTIVE STATISTIKEN 
  print("Median der imputierten INKAR-Variablen:")
  print(data_long_imputiert %>% dplyr::group_by(Jahr) %>% dplyr::summarise(across(any_of(list_varlabel), ~ median(.))))
  print("Minimum der imputierten INKAR-Variablen:")
  print(data_long_imputiert %>% dplyr::group_by(Jahr) %>% dplyr::summarise(across(any_of(list_varlabel), ~ min(.))))
  print("Maximum der imputierten INKAR-Variablen:")
  print(data_long_imputiert %>% dplyr::group_by(Jahr) %>% dplyr::summarise(across(any_of(list_varlabel), ~ max(.))))
  
}


#-----------------------------------------------------------------------------------------------------#
# FUNKTION: FUN_plot_inkar_absolute_map                                   
#-----------------------------------------------------------------------------------------------------#
#
# Karten-basierte, graphische Darstellung des Mittelwerts einer Variable über den Beobachtungszeitraum hinweg

color_values_imputiert <- c("FALSE" = "#18BC9C", "TRUE" = "#E74C3C")
label_values_imputiert <- c("FALSE" = "Beobachtet", "TRUE" = "Imputiert")


#Map-Funktion für die absoluten Werte in einem beliebigen Jahr

FUN_plot_inkar_absolute_map <- function(data_use, variable, jahr,
                                        titel = NULL, untertitel = NULL, legende = NULL) {
  variable_sym <- enquo(variable)
  
  # Filter für das gewünschte Jahr setzen
  
  # daten_gefiltert <- inkar_data %>%
  #   filter(Jahr == jahr) %>%
  #   mutate(AGS = str_pad(as.character(Kennziffer), 5, pad = "0")) %>%
  #   select(AGS, Wert = !!variable_sym)
  
  data_interm <- data_use %>% dplyr::rename("Wert"=variable) 
  
  ggplot(data_interm) +
    geom_sf(aes(fill = Wert), color = "white", size = 0.1) +
    scale_fill_viridis_c(option = "C", name="Mittelwert") +
    labs(
      title = titel %||% "Mittelwert",
      subtitle = untertitel %||% "im Beobachtungszeitraum\nnach Landkreis"
    ) +
    theme_minimal(base_size = 10) +
    theme(legend.position="bottom",
          legend.title.position="left") 
}


#-----------------------------------------------------------------------------------------------------#
# FUNKTION: FUN_plot_inkar_change_map
#-----------------------------------------------------------------------------------------------------#
#
# Funktion zur Karten-basierten, graphische Darstellung der Wert-Veränderung einer Variable vom ersten zum letzten Jahr  


#Map-Funktion für die relative Veränderung 
#mit Modus Darstellung für prozentuale und relative Werte
FUN_plot_inkar_change_map <- function(data_use, variable, jahr_start = beobZR_jahr_beginn, jahr_ende = beobZR_jahr_ende,
                                      titel = NULL, untertitel = NULL, legende = NULL,
                                      modus = c("relativ", "prozentpunkte")) {
  
  #Festlegung für Prozentpunkte und absolute Werte (dann muss Berechnung anders sein)
  #Bei Prozentpunkten wird einfach die Differenz genommen
  #Bei absoluten Werten wird die prozentuale Veränderung zwischen 2013 und 2022 berechnet
  modus <- match.arg(modus)
  variable_sym <- enquo(variable)
  
  data_interm <- data_use %>% dplyr::rename("Wert"=variable) 
  
  # Kartenplot erstellen
  ggplot(data_interm) +
    geom_sf(aes(fill = Wert), color = "white", size = 0.1) +
    scale_fill_gradient2(
      low = "red",
      mid = "white",
      high = "darkgreen",
      midpoint = 0,
      name = legende %||% if (modus == "prozentpunkte") "Veränderung\nin %-Punkten" else "Veränderung\nin %"
    ) +
    theme_minimal(base_size = 10) +
    theme(legend.position="bottom",
          legend.title.position="left") +
    labs(
      title = titel %||% paste("Wertentwicklung ", jahr_start, "zu", jahr_ende),
      subtitle = untertitel %||% "nach Landkreis"  
    )
}


#-----------------------------------------------------------------------------------------------------#
# FUNKTION: FUN_plot_inkar_crosscountytrend
#-----------------------------------------------------------------------------------------------------#
#
# Funktion zur graphische Darstellung der zeitlichen Entwicklung des kreisübergreifenden Mittelwerts einer INKAR-Variable

FUN_plot_inkar_crosscountytrend <- function(data_use, variable_name, na.rm = TRUE,
                                            titel = NULL, untertitel = NULL, legende = NULL) {
  
  
  data_crosscountymean_use <- data_use %>% 
    dplyr::rename("Wert"=variable_name, "imputiert"=paste0("imputiert_", variable_name)) %>% 
    dplyr::mutate(imputiert=as.logical(imputiert))
  
  color_values_use <- get("color_values_imputiert", envir=.GlobalEnv)
  label_values_use <- get("label_values_imputiert", envir=.GlobalEnv)
  
  # Plot
  ggplot(data_crosscountymean_use, aes(x = Jahr, y = Wert)) +
    geom_line(color = "#2C3E50", size = 1) +
    geom_point(aes(color = imputiert), size = 2) +
    scale_color_manual(
      values = color_values_use,
      labels = label_values_use,
      name = "Datenstatus"
    ) +
    labs(
      title = titel %||% "Mittlere Wertentwicklung",
      subtitle = untertitel %||% "aller Landkreise",
      y = legende %||% variable_name,
      x = "Jahr"
    ) +
    scale_x_continuous(breaks = scales::pretty_breaks()) +
    theme_minimal(base_size = 10) +
    theme(legend.position="none")
  
}


#-----------------------------------------------------------------------------------------------------#
# FUNKTION: FUN_plot_inkar_sampletrend
#-----------------------------------------------------------------------------------------------------#
#
# Funktion zur graphische Darstellung der zeitlichen Entwicklung einer INKAR-Variable in einem zuvor spezifizierten Kreis-Sample


FUN_plot_inkar_sampletrend <- function(data_use, variable_name,
                                       fun = mean, na.rm = TRUE,
                                       titel = NULL, untertitel = NULL, legende = NULL) {
  
  data_allcounties_use <- data_use %>%
    dplyr::rename("Wert"=variable_name, "imputiert"=paste0("imputiert_", variable_name)) %>%
    dplyr::filter(AGS %in% AGS_sample) %>%
    dplyr::mutate(imputiert=as.logical(imputiert))
  
  color_values_use <- get("color_values_imputiert", envir=.GlobalEnv)
  label_values_use <- get("label_values_imputiert", envir=.GlobalEnv)
  
  # Plot
  ggplot(data_allcounties_use, aes(x = Jahr, y = Wert)) +
    geom_line(color = "#2C3E50", size = 1) +
    geom_point(aes(color = imputiert), size = 2) +
    scale_color_manual(
      values = color_values_use,
      labels = label_values_use,
      name = "Datenstatus"
    ) +
    labs(
      title = titel %||% paste0("Kreisspezifische Entwicklung"),
      subtitle = untertitel %||% "stratifizierter Zufallsstichprobe (n=16, 1 Landkreis je BL)",
      y = legende %||% variable_name,
      x = "Jahr"
      # , caption = "Quelle: INKAR / BKG"
    ) +
    scale_x_continuous(breaks = scales::pretty_breaks()) +
    theme_minimal(base_size = 10) +
    theme(legend.position="bottom",
          legend.title.position="left") +
    facet_wrap(vars(AGS), ncol=4)
}


#-----------------------------------------------------------------------------------------------------#
# FUNKTION: FUN_create_plots
#-----------------------------------------------------------------------------------------------------#
#
# Funktion zur Erstellung aller Plots


FUN_create_plots <- function(label_kategorie){
  
  shp_aggr_use <- get(paste0("shp_aggr_", label_kategorie), envir=.GlobalEnv)
  data_crosscountymean_use <- get(paste0("data_crosscountymean_", label_kategorie), envir=.GlobalEnv)
  data_inkar_use  <- get(paste0("data_", label_kategorie), envir=.GlobalEnv) 
  list_varlabel_title <- get(paste0("list_varlabel_", label_kategorie), envir=.GlobalEnv)
  
  
  list_plots_overview_out <- llply(list_varlabel_title, function(varlabel_title){
    
    varlabel <- varlabel_title[1]
    vartitle <- varlabel_title[2]
    
    plot_absolutemap_out <- FUN_plot_inkar_absolute_map(data_use=shp_aggr_use, variable=paste0(varlabel, "_mean"), jahr=2015,
                                                        titel = NULL, untertitel = NULL, legende = NULL)
    
    plot_changemap_out <- FUN_plot_inkar_change_map(data_use=shp_aggr_use, variable=paste0(varlabel, "_relchange"), jahr_start = beobZR_jahr_beginn, jahr_ende = beobZR_jahr_ende,
                                                    titel = NULL, untertitel = NULL, legende = NULL,
                                                    modus = "relativ")
    
    
    plot_crosscountytrend_out <- FUN_plot_inkar_crosscountytrend(data_use=data_crosscountymean_use, variable_name=varlabel,
                                                                 na.rm = TRUE, titel = NULL, untertitel = NULL, legende = NULL)
    
    plot_sampletrend_out <- FUN_plot_inkar_sampletrend(data_use=data_inkar_use, variable_name=varlabel,
                                                       fun = mean, na.rm = TRUE,
                                                       titel = NULL, untertitel = NULL, legende = NULL)
    
    list_plots_out <- list(plot_absolutemap_out, plot_changemap_out, plot_crosscountytrend_out, plot_sampletrend_out)
    
    # assign(paste0("list_plots_", varlabel), list_plots_out, envir=.GlobalEnv)
    
    arrangeGrob(
      grobs = list_plots_out,
      widths = c(2, 3),
      layout_matrix = rbind(c(1, 3),
                            c(1, 4),
                            c(2, 4),
                            c(2, 4)),
      top=textGrob(
        vartitle,
        gp = gpar(fontsize = 18),
        hjust = 0.5,
        x = 0.5),
      bottom = textGrob(
        "Quelle: INKAR / BKG",
        gp = gpar(fontsize = 10),
        hjust = 1,
        x = 1)
    )
    
  })
  
  names(list_plots_overview_out) <- sapply(list_varlabel_title, "[[", 1)
  
  # SAVE LIST TO GLOBAL ENVIRONMENT
  assign(paste0("list_plots_overview_", label_kategorie), list_plots_overview_out, envir=.GlobalEnv)
  
  # PRINT PLOTS
  walk(list_plots_overview_out, grid.draw)
  
  # EXPORT TO PDF
  # pdf(paste0("plots_overview_", label_kategorie ,".pdf"), width = 8.27, height = 11.69)  # A4 size
  print_plots <- marrangeGrob(list_plots_overview_out, nrow=1, ncol=1)
  ggsave(paste0("plots_overview_", label_kategorie ,".pdf"), print_plots, width = 21, height = 29.7, units = "cm")
  # dev.off
}


#-----------------------------------------------------------------------------------------------------#
# FUNKTION: FUN_call_red_impute_plot
#-----------------------------------------------------------------------------------------------------#
#
# Funktion zum Aufruf aller Funktionen für alle INKAR-Kategorien

FUN_call_workflow <- function(list_label_kategorie){
  
  for(label_kategorie in list_label_kategorie){
    FUN_einlesen(label_kategorie)
    FUN_imputieren(label_kategorie)
    FUN_create_plots(label_kategorie)
  }
}



#-----------------------------------------------------------------------------------------------------#
#
# VARIABLEN-LISTEN DER INKAR-KATEGORIEN
#
#-----------------------------------------------------------------------------------------------------#

#-----------------------------------------------------------------------------------------------------#
# GESUNDHEITSVERSORGUNG
#-----------------------------------------------------------------------------------------------------#

# VARIABLEN 

# KH_BETTEN: Krankenhausbetten je 1.000 Einwohner
# HAUSÄRZTE: Hausärzte je 10.000 Einwohner
# PFLEGEBEDÜRFTIGE: Pflegebedürftige je 100 Einwohner
# ANTEIL_STAT_DAUERPFLEGE: Anteil der Pflegebedürftigen in stationärer Dauerpflege an den Pflegebedürftigen insgesamt
# ANTEIL_PFLEGEGELD: Anteil der Empfänger von Pflegegeld an den Pflegebedürftigen insgesamt
# PFLEGEPERSONAL: Personal in Pflegeheimen je 100 vollstationärer Pflegebedürftiger
# PFLEGEHEIMPLÄTZE: Verfügbare Plätze in Pflegeheimen je 10.000 Einwohner

list_varlabel_Gesundheitsversorgung <- list(c("KH_BETTEN", "Krankenhausbetten je 1.000 Einwohner"),
                                            c("HAUSÄRZTE", "Hausärzte je 10.000 Einwohner"),
                                            c("PFLEGEBEDÜRFTIGE", "Pflegebedürftige je 100 Einwohner"),
                                            c("ANTEIL_STAT_DAUERPFLEGE", "Anteil der Pflegebedürftigen in stationärer Dauerpflege an den Pflegebedürftigen insgesamt"),
                                            c("ANTEIL_PFLEGEGELD", "Anteil der Empfänger von Pflegegeld an den Pflegebedürftigen insgesamt"),
                                            c("PFLEGEPERSONAL", "Personal in Pflegeheimen je 100 vollstationärer Pflegebedürftiger"),
                                            c("PFLEGEHEIMPLÄTZE", "Verfügbare Plätze in Pflegeheimen je 10.000 Einwohner"))

#-----------------------------------------------------------------------------------------------------#
# LEISTUNGSBEREICH: SOZIO-ÖKONOMIE
#-----------------------------------------------------------------------------------------------------#

# VARIABLEN 

# ANTEIL_ARBEITSLOS: Anteil der Arbeitslosen an den zivilen Erwerbspersonen
# ANTEIL_PRIMÄR_SEKTOR: Anteil der Erwerbstätigen im Primären Sektor an den Erwerbstätige
# ANTEIL_SEKUNDÄR_SEKTOR: Anteil der Erwerbstätigen im Sekundären Sektor an den Erwerbstätigen
# SCHULABGÄNGER_OHNE_ABSCHLUSS: Anteil der Schulabgänger ohne Abschluss 
# ANTEIL_AKADEMIKER: Anteil Beschäftigter mit akademischem Berufsabschluss
# HAUSHALTSEINKOMMEN: Durchschnittliches Haushaltseinkommen in Euro je Einwohner
# BRUTTOVERDIENST: Monatlicher Bruttoverdienst von Arbeitnehmern in Euro
# SCHULDNERQUOTE: Private Schuldner je 100 Einwohner ab 18 Jahre
# SV_BESCHÄFTIGTE: SV Beschäftigte je 100 Einwohner im erwerbsfähigen Alter
# STEUEREINNAHMEN: Steuereinnahmen der Gemeinden und Gemeindeverbände in Euro je Einwohner

list_varlabel_Sozioökonomie <- list(c("SV_BESCHÄFTIGTE", "SV Beschäftigte je 100 Einwohner im erwerbsfähigen Alter"),
                                    c("ANTEIL_ARBEITSLOS", "Anteil der Arbeitslosen an den zivilen Erwerbspersonen"), 
                                    c("ANTEIL_AKADEMIKER", "Anteil Beschäftigter mit akademischem Berufsabschluss"),
                                    c("ANTEIL_PRIMÄR_SEKTOR", "Anteil der Erwerbstätigen im Primären Sektor an den Erwerbstätige"), 
                                    c("ANTEIL_SEKUNDÄR_SEKTOR", "Anteil der Erwerbstätigen im Sekundären Sektor an den Erwerbstätigen"), 
                                    c("SCHULABGÄNGER_OHNE_ABSCHLUSS", "Anteil der Schulabgänger ohne Abschluss"),
                                    c("HAUSHALTSEINKOMMEN", "Durchschnittliches Haushaltseinkommen in Euro je Einwohner"),  
                                    c("BRUTTOVERDIENST", "Monatlicher Bruttoverdienst von Arbeitnehmern in Euro"), 
                                    c("SCHULDNERQUOTE", "Private Schuldner je 100 Einwohner ab 18 Jahre"),
                                    c("STEUEREINNAHMEN", "Steuereinnahmen der Gemeinden und Gemeindeverbände in Euro je Einwohner"))

#-----------------------------------------------------------------------------------------------------#
# SIEDLUNGSSTRUKTUR
#-----------------------------------------------------------------------------------------------------#

# VARIABLEN 

# ANTEIL_SIEDLUNGS_VERKEHRSFLÄCHE: Anteil der Siedlungs- und Verkehrsfläche an der Fläche in %
# SIEDLUNGSDICHTE: Einwohner je km^2
# SIEDLUNGSDICHTE_JE_SuV_FLÄCHE: Einwohner je km^2 Siedlungs- und Verkehrsfläche
# ERHOLUNGSFLÄCHE: Erholungsfläche je Einwohner in m^2
# FREIFLÄCHE: Freifläche je Einwohner in m^2
# NATRUNAHE_FLÄCHE: Naturnähere Fläche je Einwohner in m^2
# PKW_DICHTE: PKW je 1.000 Einwohner
# STICKSTOFFÜBERSCHUSS: Überschuss der Stickstof-Flächenbilanz der landwirtschaftlich genutzten Fläche in kg N pro ha FL
# WOHNFLÄCHE: Wohnfläche je Einwohner in m^2

list_varlabel_Siedlungsstruktur <- list(c("ANTEIL_SIEDLUNGS_VERKEHRSFLÄCHE", "Anteil der Siedlungs- und Verkehrsfläche an der Fläche in %") ,
                                        c("SIEDLUNGSDICHTE", "Einwohner je km^2"),
                                        c("SIEDLUNGSDICHTE_JE_SuV_FLÄCHE",  "Einwohner je km^2 Siedlungs- und Verkehrsfläche"),
                                        c("ERHOLUNGSFLÄCHE", "Erholungsfläche je Einwohner in m^2"),
                                        c("FREIFLÄCHE", "Freifläche je Einwohner in m^2"),
                                        c("NATRUNAHE_FLÄCHE", "Naturnähere Fläche je Einwohner in m^2"),
                                        c("PKW_DICHTE", "PKW je 1.000 Einwohner"),
                                        c("STICKSTOFFÜBERSCHUSS", "Überschuss der Stickstof-Flächenbilanz der landwirtschaftlich genutzten Fläche in kg N pro ha FL"),
                                        c("WOHNFLÄCHE", "Wohnfläche je Einwohner in m^2"))

#-----------------------------------------------------------------------------------------------------#
# DEMOGRAPHIE
#-----------------------------------------------------------------------------------------------------#

# VARIABLEN 

# BEVÖLKERUNG: Bevölkerung gesamt
# EW_u6: Einwohner unter 6 Jahren
# EW_50bis65: Einwohner zwischen 50 und 65
# EW_65bis75: Einwohner zwischen 65 und 75
# EW_75bis85: Einwohner zwischen 75 und 85
# EW_ü85: Einwohner über 85
# DURCHSCHNITTSALTER: Durchschnittsalter in Jahren
# FRAUENANTEIL: Frauenanteil an der Gesamtbevölkerung
# ANTEIL_WEIBLICH_EW_ü85: Anteil weiblicher Einwohnerinnen über 85 an dieser Altersgruppe
# ANTEIL_WEIBLICH_EW_65bis75: Anteil weiblicher Einwohnerinnen zwischen 65 und 75 an dieser Altersgruppe
# ANTEIL_WEIBLICH_EW_75bis85: Anteil weiblicher Einwohnerinnen zwischen 75 und 85 an dieser Altersgruppe

list_varlabel_Demographie <- list(c("BEVÖLKERUNG", "Bevölkerungzahl"),
                                  c("EW_u6", "Einwohner unter 6 Jahren"),
                                  c("EW_50bis65", "Einwohner zwischen 50 und 65"),
                                  c("EW_65bis75", "Einwohner zwischen 65 und 75"),
                                  c("EW_75bis85", "Einwohner zwischen 75 und 85"),
                                  c("EW_ü85", "Einwohner über 85"),
                                  c("DURCHSCHNITTSALTER", "Durchschnittsalter in Jahren"),
                                  c("FRAUENANTEIL", "Frauenanteil an der Gesamtbevölkerung"),
                                  c("ANTEIL_WEIBLICH_EW_ü85", "Anteil weiblicher Einwohnerinnen über 85 an dieser Altersgruppe"),
                                  c("ANTEIL_WEIBLICH_EW_65bis75", "Anteil weiblicher Einwohnerinnen zwischen 65 und 75 an dieser Altersgruppe"),
                                  c("ANTEIL_WEIBLICH_EW_75bis85", "Anteil weiblicher Einwohnerinnen zwischen 75 und 85 an dieser Altersgruppe")
)



#-----------------------------------------------------------------------------------------------------#
#
# EINLESEN, IMPUTIEREN UND GRAPHISCHE DARSTELLUNG ALLER INKAR-KATEGORIEN
#
#-----------------------------------------------------------------------------------------------------#

FUN_call_workflow(list_inkar_kategorien)



#-----------------------------------------------------------------------------------------------------#
#
# ERGÄNZENDER SCHRITT ZUR EXTERNEN VALIDIERUNG
#
#-----------------------------------------------------------------------------------------------------#


for(kategorie in list_inkar_kategorien){
  validierung_mean_eingelesen <- FUN_einlesen(kategorie)
  
  file_path_xlsx <- paste0("Validierung/INKAR_Validierung-Import_", kategorie, ".xlsx")
  
  wb = loadWorkbook(file_path_xlsx)
  removeSheet(wb, sheetName = "Imported_R_Means" )
  saveWorkbook(wb, file_path_xlsx)
  
  write.xlsx(validierung_mean_eingelesen,
             file=paste0("Validierung/INKAR_Validierung-Import_", kategorie, ".xlsx"),
             sheetName="Imported_R_Means",
             append=TRUE)
}

# Die Validierung erfolgt über die Dateien im Unterordner Validierung. Bei Veränderung der Datenzeiträume oder der Variablen
# müssen ggf. nochmal Änderungen vorgenommen werden. In den Excel-Dateien sollten auf dem Sheet "Durchschnittswerte" keine Abweichugen
# zwischen den Originaldateien und den Eingelesenen Werten bestehen. Dies ist aus dem dortigen Abschnitt "Differenz Original und Eingelesen"
# erkenntlich. 

# Zusätzlich sollte der Output in der Console auf Auffälligkeiten geprüft werden, sowie die PDF-Dateien mit den visuellen Aufbereitungen 
# zu den einzelnen Variablen. 

#-----------------------------------------------------------------------------------------------------#
#
# ZUSAMMENFÜHREN DER TABELLEN VERSCHIEDENER KATEGORIEN
#   & EXPORT
#
#-----------------------------------------------------------------------------------------------------#

# ZUSAMMENFÜHREN DER VERSCHIEDENEN KATEGORIEN
data_inkar_export <- list(data_Demographie, data_Siedlungsstruktur, data_Gesundheitsversorgung, data_Sozioökonomie) %>%
  join_all(type="full", by=c("AGS", "Raumeinheit", "Aggregat", "Jahr")) %>%
  dplyr::select(-any_of(starts_with("imputiert_"))) %>%
  dplyr::mutate(across(where(is.numeric), ~ round(., 2)))


# EXPORT
write_delim(data_inkar_export, 
            file="S:/02_Institut/Projekte/2023_HeWeCon/06_Studiendokumentation/04_Daten_Datenaufbereitung/data_INKAR/data_INKAR.csv", 
            delim = ";",
            quote="needed")

save(data_inkar_export, 
     file="S:/02_Institut/Projekte/2023_HeWeCon/06_Studiendokumentation/04_Daten_Datenaufbereitung/data_INKAR/data_INKAR.RData")


