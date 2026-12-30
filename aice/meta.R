###########################################################################################################################
#
#  Copyright (c) 2026 Dr. Maximilian Hanusch / Landkreis Prignitz.
#  
#  All rights reserved. This software is not licensed for distribution, modification, 
#  or commercial use without explicit written permission from the author.
#
###########################################################################################################################
#
#------------------------------------------------------------------------------- 
#  LIBS:  |
#---------
# Hier werden zusätzlich benötigte Libraries eingebunden:
#
# NICHTS
#
################################################################################
#------------------------------------------------------------------------------- 
#  PATHS:  |
#----------
# Hier werden die wichtigsten Dateipfade festegelegt:
  # Aktueller Pfad  ->  Projektpfad
  m_PathProject     <- getwd()
  # Datenverzeichniss:  Hauptverzeichnis, in dem die Daten (KF-Daten und Selektionsansätze) liegen:. 
  m_PathRootDat     <- paste0(m_PathProject,"/aice/data")
  # Verzeichnis mit den Kauffalldaten:
  m_PathKaufDat     <- paste0(m_PathRootDat,"/Kauffalldaten") #m_PathKaufDat <- "Q:/ausgabe/abgabedateien"
  # Verzeichnis mit den Selektionsansätzen:
  m_PathSelektAns   <- paste0(m_PathRootDat,"/Selektionsansaetze")
  # Verzeichnis mit abgespeicherten selektierten Daten:
  m_PathSelektionen <- paste0(m_PathRootDat,"/Selektionen")
  # Verzeichnis mit den Metadaten:
  m_PathMetaDat     <- paste0(m_PathProject,"/aice/meta")
  # Pfad zum Codeverzeichniss:
  m_PathAice        <-  paste0(m_PathProject,"/aice")
#
################################################################################
#------------------------------------------------------------------------------- 
#  KONSTANTEN: |
#--------------
  # File-Encoding;
  AKS_FILE_ENCODING <- "Windows-1252"
  STD_FILE_ENCODING <- "" # (UTF-8)
#
################################################################################
#------------------------------------------------------------------------------- 
# GRUA-LABELS: |
#--------------  
  # Hauptkategorien:
  GLABS  <- c("bb","ei","uf")
  # Untergkategorien von "uf":
  GUFLABS  <- c("ub","lf","gf","sf")
  # Kategorien aufgeschlüsselt:
  GSLABS <- c("bb","ei","ub","lf","gf","sf")
  # Alle Kategorien
  GALABS <- c(GLABS, GUFLABS)
  #
  meta_check_grua = function(label = NA_character_, TYPE = GALABS) {
    if (is.null(label) | is.na(label)) {
      return(FALSE) 
    } else {
      return(label %in% TYPE)
    }
  }
  #
  meta_cmp_gruas = function(grua1 = NA_character_, grua2 = NA_character_) {
    if (is.na(grua1) & is.na(grua2)) {
      return(TRUE)
    } else if (is.na(grua1) | is.na(grua2)) {
      return(FALSE) 
    } else if (grua1 == grua2) {
      return(TRUE)
    } else {
      return(FALSE)      
    }
  }
  #
################################################################################
#------------------------------------------------------------------------------- 
# Messages: |
#------------  
  supMsg = suppressMessages
  supWrn = suppressWarnings
#
################################################################################
#------------------------------------------------------------------------------- 
# Dateiauswahl: |
#--------------- 
  meta_try_file.choose = function(folder_path = "") {
    path_varname <- deparse(substitute(folder_path))
    if (!dir.exists(folder_path)) {
      message("Standardpfad fuer die entsprechenden Daten existiert nicht ~ siehe meta.R: '", path_varname, "'")
      return (NA_character_)
    } else {
      message("")
      message("Bitte Selektionsansatz via Open-Dialog auswaehlen.")
      # Pfad sichern:
      tmpPath <- getwd()
      setwd(folder_path)
      file_path <- tryCatch(file.choose(),
                            error = function(e) {
                              message(e)
                              NA_character_
                            })
      # urspruenglichen Pfad wiederherstellen:
      setwd(tmpPath)
      return(file_path)
    }
  }
