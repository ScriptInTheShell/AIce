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
# Hinweise: Beim erstellen von logishcen Ausdruecken sind die folgenden Regeln zu beachten:
# Rang	Operator Auswertungsrichtung
# 1     ()	     Innen nach außen
# 2     !	       Rechts nach links
# 3     &        Links nach rechts
# 4     |	       Links nach rechts
#-------------------------------------------------------------------------------
# 
aice_helper_selex_logex_conv = function(logex = "", lgt = 1, tok = "MSK") {
  #
  # Ein paar Fehleingaben abprüfen:
  if ((logex == "") | (lgt < 1) | tok == "") {
    warning(paste0("Fehleingabe ~ bitte pruefen:  {logex: ", logex, "}  ~  {lgt: ", lgt, "}  ~  {tok: ", tok,"}"))
    return (NULL)
  }
  # Gibt es Symbole, die da gar nicht reingehoeren?:
  # Alleinstehende Nullen (0, 00, 000 etc.) werden spaeter mit abgeprueft:
  if (!grepl("^[0-9 ()!&|]+$", logex)) {
    message("'NULL zurueckgegeben':  In 'logex' sind nur erlaubt: '(',')','!','&','|',' '")
    return(NULL) 
  }
  # Gibt genauso viele oeffnende wie schliessende Klammern - und zwar in der richtigen Reihenfolge?:
  if (!aice_helper_selex_klammer_check(logex)) {
    # Detailmeldung schon durch den helper: 
    message(paste0("'NULL' zurueckgegeben:  Klammerung in logex ueberpruefen:  ", logex))
    return(NULL) 
  }
  #
  nump <- gregexpr("[0-9]+", logex)
  spos <- as.vector(nump[[1]])
  #
  if (!aice_helper_gregexpr_check(spos)) {
    message("'NULL' zurueckgegeben:  In 'logex' sind keine Platzhalternummern enthalten.")
    return(NULL)
  }
  lgth <- attr(nump[[1]], "match.length")
  epos <- spos + lgth -1
  #  
  nAnz <- length(spos)
  # Testen, ob die Platzhalternummern mit der Laenge der ASel-Liste kompatibel ist:
  nmbs <- c()
  for (i in 1:nAnz) {
    nmb_str <- substr(logex, start = spos[i], stop = epos[i])
    if (grepl("^0", nmb_str)) {
      message(paste0("'NULL' zurueckgegeben:  In 'logex' sind Platzhalternummern mit fuehrenden Nullen enthalten:  '", nmb_str,"'"))
      return(NULL)
    }
    nmbs <- c(nmbs, as.integer(nmb_str))
  }
  if ((min(nmbs) < 1) | (max(nmbs) > lgt)) {
    message(paste0("Platzhalternummern muessen zwischen 1 und ", lgt," liegen!"))
    return(NULL) 
  }
  # Tokenersetzung durchfuehren:
  retex <- logex
  lretex <- nchar(retex)
  for (i in 1:nAnz) {
      astr <- substr(retex, start = 0, stop = spos[i]-1)
      estr <- substr(retex, start = epos[i] + 1, stop = lretex)
     retex <- paste0(astr, tok, "[[", nmbs[i], "]]", estr)
    lretex <- nchar(retex)
    #
    spos <- spos + nchar(tok) + nchar("[[]]")
    epos <- epos + nchar(tok) + nchar("[[]]")
  }
  return(retex)
}
#
#-------------------------------------------------------------------------------
# 
aice_helper_gregexpr_check = function(val = -1) {
  if (length(val) == 1) {
    if (val == -1) {
      return(FALSE)
    }
  }
  return(TRUE)
}
#
#-------------------------------------------------------------------------------
# 
aice_helper_selex_klammer_check = function(logex = "") {
  posB <- as.vector(gregexpr("[()]", logex)[[1]])
  #
  if (!aice_helper_gregexpr_check(posB)) {
    # gar keine Klammern vorhanden: 
    return(TRUE)
  } else {
    nAnz <- length(posB)
  }
  # Ab hier ist klar, dass mindestens eine Klammer existiert. 
  pOB <- as.vector(gregexpr("[(]", logex)[[1]]) 
  pCB <- as.vector(gregexpr("[)]", logex)[[1]])
  # Wir schauen, ob diese Klammer alleine ist:
  if (!aice_helper_gregexpr_check(pOB)) {
    message("Fehleingabe: logex entaelt keine '(' aber ", length(pCB),"-mal ')'.")
    return(FALSE) 
  } else if (!aice_helper_gregexpr_check(pCB)) {
    message("Fehleingabe: logex entaelt keine ')' aber ", length(pOB),"-mal '('.")
    return(FALSE) 
  }
  # 
  netto <- 0
  for (i in 1:nAnz) {
    if (posB[i] %in% pOB) {
      netto <- netto + 1
    } else if ((posB[i] %in% pCB)){
      netto <- netto - 1
    } 
    if (netto < 0) {
      message("Fehleingabe: logex entaelt mindestens eine ')' ohne vorangehende '('.")
      return (FALSE) 
    }
  }
  # 
  if (netto != 0) {
    message("Fehleingabe: logex entaelt ", netto ,"-mal zu viele '('.")
    return(FALSE)
  }
  return(TRUE)  
}
