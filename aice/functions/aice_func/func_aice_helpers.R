###########################################################################################################################
#
#  Copyright (c) 2026 Dr. Maximilian Hanusch / Landkreis Prignitz.
#  
#  All rights reserved. This software is not licensed for distribution, modification, 
#  or commercial use without explicit written permission from the author.
#
###########################################################################################################################
#
# aice
#
#-------------------------------------------------------------------------------
## 
# File-Loader-Helper - Ueberpruft den Pfad und managed file.choose()
aice_helper_check_Data_FilePath_Load = function(.self, DatPath = "") {
  if (DatPath == "") {
    # Benutzerauswahl Selektions-CSV:
    return(meta_try_file.choose(m_PathSelektionen))
  } else if (!dir.exists(DatPath) & file.exists(DatPath)) {
    message("Lade Selektionsdaten via uebergebenem Dateifpad.")
    return(DatPath)
  } else {
    message(paste0("Die angebgebene Datei existiert nicht: '", DatPath, "'"))
    if (dir.exists(DatPath)) {
      message("Der uebergebene Pfad verweist auf einen Ordner und nicht auf eine Datei!")
    }
    return(NA_character_)
  }
}
#
#-------------------------------------------------------------------------------
## 
# File-Write-Helper - Ueberpruft den Pfad und managed file.choose()
aice_helper_check_Data_FilePath_Write = function(.self, SelPath = "") {
  if (SelPath == "") {
    # Benutzerauswahl Selektions-csv:
    return(meta_try_file.choose(m_PathSelektionen))
  } else if (dir.exists(SelPath)) {
    message("Der uebergebene Pfad verweist auf einen Ordner und nicht auf eine Datei!")
    return(NA_character_)
  } else {
    message("Speichere Selektionsansatz via uebergebenem Dateifpad.")
    return(SelPath)
  }
}
