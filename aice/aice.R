###########################################################################################################################
#
#  Copyright (c) 2026 Dr. Maximilian Hanusch / Landkreis Prignitz.
#  
#  All rights reserved. This software is not licensed for distribution, modification, 
#  or commercial use without explicit written permission from the author.
#
###########################################################################################################################
#----------------
# AKS-INTERFACE |
#---------------
# Version:      1.1.1-beta
# Author:       Dr. Maximilian Hanusch
# Maintainer:   Dr. Maximilian Hanusch  ~  "maximilian.hanusch@lkprignitz.de"
#
###########################################################################################################################
#
source("aice/meta.R")
source("aice/functions/com_func/func_com_meta.R")
source("aice/functions/aice_func/func_aice_meta.R")
source("aice/asel.R")
#
###########################################################################################################################
#--------------------------------------------------------------------------------------------------------------------------
#  AKS-INTERFACE.REFERENCE-CLASS  |
#----------------------------------
#
aice.rc <- setRefClass(
 # Name der RC-Klasse
  "AKS_Interface",
 #------------------------------------------------------------------------------
 #------------------------------------------------------------------------------ 
 # DATENFELDER |
 #-------------
  fields = list(
  ##  
  ## KAUFFALLDATEN:
  # Kauffalldaten-Liste ~ data.frame - indiziert durch Labels: "bb","ei","ub","lf","gf","sf"
    KFdataList.df  = "list",
  # Vorselektierte (gefilterte) KFdataList.df - vgl. setFilter, rmvFilter
    FltrKFdataList.df  = "list",
  # Flag - Daten geladen
    DataLoaded.log = "logical",
  ##
  ## ELEMENTEKATALOGDATEN:
  # Elementekatalog-Liste ~ data.frame - indiziert durch Labels: "bb","ei","ub","lf","gf","sf"
  #     colnames = Kurzbezeichnungen, Zeile_1 = Identifier - jeweils in der Reihenfolge wie im Urdatensatz
    ElemIdList.df  = "list", 
  # Hauptkatalog - enthaelt die GRUA-unspezifischen Eintraege aus "HauptKTG.csv"
    ElHptKTG.df    = "data.frame",
  # Sonderkatalog-Liste ~ data,frame - indiziert durch Labels: "bb","ei","ub","lf","gf","sf"
  # MOMENTAN LEER:  enthaelt die GRUA-spezifischen Eintraege 
  #                 ~ ausgelagert aus "Elementekatalog.csv" in "SonderKTG_<grua>.csv"
    ElSndKtgList.df = "list",
  ##
  ## SELEKTIONSDATEN
  # Liste mit den bereits getaetigten Selektionen - jeder Listeneintrag von Form: 
  #     list(ASEL, MASK)
  #          ASEL = Selektionsanssatz-ASel (enthaelt u.a. die GRUA),
  #          MASK = logischer Vektor (TRUE = positiv selektiert), 
    SelectionList.df  = "list",
  # Anzahl der bereits getaetigten Selektionen:
    AnzSelections.int = "integer"
  ),
 #------------------------------------------------------------------------------
 #------------------------------------------------------------------------------
 # METHODEN: |
 #-----------
  methods = list(
 #------------------------------------------------------------------------------
 # KONSTRUKTOR/DESTRUKTOR: |
 #------------------------- 
  # KONSTRUKTOR:
  #   laedt die Kauffalldaten falls gewuenscht
  #   laedt alle ELEMENTKATALOGDATEN
    initialize = function(loadData = TRUE) {
      # Variablen initialisieren:
      .self$KFdataList.df     <- list()
      .self$FltrKFdataList.df <- list()
      .self$DataLoaded.log    <- FALSE
      .self$ElemIdList.df     <- list() 
      .self$ElHptKTG.df       <- data.frame()
      .self$ElSndKtgList.df   <- list()
      #
      .self$SelectionList.df  <- list()
      .self$AnzSelections.int <- 0L
      #
      # Elemenete-Kataloge laden
      .self$loadKtgs(m_PathMetaDat)
      # Kaufall-Daten laden, falls gewuescht:
      if (loadData) {
        # Daten Laden:
        .self$loadData(m_PathKaufDat)
      }
    },
  # DESTRUKTOR:
    finalize = function()  {
      # print("Aufruf des aice.rc Destruktors.")
    },
  # ELEMENTE-KATALOG-LOADER:  wegen Umfang ausgelagert in "aice_func_load_data.R"
    loadKtgs = com_load_ktgs,
  # DATA-LOADER:  wegen Umfang ausgelagert in "aice_func_load_data.R"
    loadData = aice_load_data,
 #
 #------------------------------------------------------------------------------
 # SELEKTIONS-METHODEN: |
 #---------------------- 
  # selectMask - selektiert in FltrKFdataList.df via Mask
  # die Selektion wird NICHT intern abgespeichert
    selectMask = function(GRUA = NA_character_, mask = NULL, TPCST = FALSE) {
      if (!meta_check_grua(GRUA, TYPE = GSLABS)) {
        warning("aice.rc$selectMask: Keine gueltige GRUA uebergeben: 'bb', 'ei', 'ub', 'lf', 'gf', 'sf' ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      if (class(mask) != "logical") {
        warning("aice.rc$selectMask: Keine gueltige Selektionsmaske uebergeben, die selektiert werden kann ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      if (length(mask) != nrow(.self$FltrKFdataList.df[[GRUA]])) {
        warning(paste0("aice.rc$selectMask: Laenge der Selektionsmaske ~ ", length(mask), " ist ungleich der Anzahl der durchzuselektierenden Kauffaelle ~ ", nrow(.self$FltrKFdataList.df[[GRUA]]), "."))
      }
      retData <- .self$FltrKFdataList.df[[GRUA]][which(mask),]
      message(paste0(length(which(mask)), " Kauffaelle selektiert."))
      if (TPCST) {
        retData <- .self$typeCast(retData, GRUA)
      }
      return(retData)
    },  
  # selectMaskDirect - selektiert in data via Mask  
    selectMaskDirect = function(data = NULL, mask = NULL, TPCST = FALSE, GRUA = NA_character_) {
      if (class(data) != "data.frame") {
        warning("aice.rc$selectMaskDirect: Keine gueltigen Daten uebergeben, die selektiert werden koennen ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      if (class(mask) != "logical") {
        warning("aice.rc$selectMaskDirect: Keine gueltige Selektionsmaske uebergeben, anhand derer selektiert werden kann ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      if (length(mask) != nrow(data)) {
        warning(paste0("aice.rc$selectMaskDirect: Laenge der Selektionsmaske ~ ", length(mask), " ist ungleich der Anzahl der durchzuselektierenden Kauffaelle ~ ", nrow(data), "."))
      }
      retData <- data[which(mask),]
      message(paste0(length(which(mask)), " Kauffaelle selektiert."))
      if (TPCST) {
        retData <- .self$typeCast(retData, GRUA)
      }
      return(retData)
    },
  # selectDirect 
  # - wie select, selektiert aber aus "data" und nicht aus ".self$FltrKFdataList.df"
  # - die GRUA im asel-Objekt wird nur in "typeCast()" benutzt
  # - wird kein ASel uebergeben
  # - die Selektion wird NICHT intern abgespeichert
    selectDirect = function(data = NULL, aselObjPth = NULL, INVERT = FALSE, MASK = FALSE, TPCST = FALSE, GRUA = NA_character_) {
      if (class(data) != "data.frame") {
        warning("aice.rc$selectDirect: Keine gueltigen Daten uebergeben, die selektiert werden koennen ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      # Da wir direkt selektieren, interessiert uns die GRUA nicht:     -------------------
      # Fuer typeCast() unten wird stur die uebergebene GRUA verwendet!
      AselObj.lst <- .self$hlpCheckASelArg(aselObjPth, INVERT = INVERT, DoGruaCheck = FALSE)
      if (is.null(AselObj.lst)) {
        # Entsprechende Warnmeldungen werden bereits von "hlpCheckASelArg()" generiert:
        return(NULL) 
      }
      # selektieren:
      blnMask <- rep(TRUE,  times = nrow(data))
      #
      for (tmp_asel in AselObj.lst) {
        blnMask <- blnMask & tmp_asel$select(data)
      }
      if (MASK) {
        return(blnMask)
      } else {
        vRows   <- which(blnMask)
        AnzRws  <- length(vRows)
        retData <- data[vRows,]
        message(paste0(AnzRws, " Kauffaelle selektiert."))
        ## daten zurueckgeben:
        if (TPCST) {
          retData <- .self$typeCast(retData, GRUA)
        }
        return(retData)
      }
    },
  # selectSelda - Selektiert aus der entsprechenden intern abgespeicherten Selektion:
    selectSelda = function(aselObjPth = NULL, Index = 0, INVERT = FALSE, TPCST = TRUE) {
      if (!.self$DataLoaded.log) {
        warning("aice.rc$selectSelda: Keine Daten geladen, die selektiert werden koennen ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      AselObj.lst <- .self$hlpCheckASelArg(aselObjPth, INVERT = INVERT, DoGruaCheck = TRUE)
      if (is.null(AselObj.lst)) {
        # Entsprechende Warnmeldungen werden bereits von "hlpCheckASelArg()" generiert:
        return(NULL) 
      }
      # Metaliste der ausgewaehlten Selektion anfordern:
      metaList <- .self$getSelda(Index = Index, META = TRUE, TPCST = FALSE) |> supWrn()
      if (is.null(metaList)) {
        warning("aice.rc$selectSelda: Fehler in getSelda() ~ keine Daten gefunden ~ 'NULL' zurueck gegeben!")
        return(NULL)
      }
      # ASels zu einer Liste Zusammenfuegen:
      ASel.lst <- append(AselObj.lst, metaList$ASELS)
      # Hiermit selektieren:
      # - insbesondere wird dann hier auch geklont
      # - insbesondere wird hier dann auch nochmal geprueft, ob die GRUAs zusammenpassen   !!!
      .self$select(ASel.lst, INVERT = FALSE, TPCST = TPCST)
    },
  # select - Selektiert die Daten via uebergebenem asel.rc-Objekt:
  # aselObjPth:
  #    asel.rc-Obj. es wird via dem uebergebenen ASel selektiert 
  #    NULL / ""    es wird neues asel erzeugt und via Open-Dialog geladen (in asel_load_sela)
  #    "<Pfad>"     es wird neues asel erzeugt und der Selektionsansatz unter "<Pfad>" geladen (in asel_load_sela)  
    select = function(aselObjPth = NULL, INVERT = FALSE, TPCST = TRUE) {
      if (!.self$DataLoaded.log) {
        warning("aice.rc$select: Keine Daten geladen, die selektiert werden koennen ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      AselObj.lst <- .self$hlpCheckASelArg(aselObjPth, INVERT = INVERT, DoGruaCheck = TRUE)
      if (is.null(AselObj.lst)) {
        # Entsprechende Warnmeldungen werden bereits von "hlpCheckASelArg()" generiert:
        return(NULL) 
      }
      # GRUA verschaffen:
      tmpGrua <- AselObj.lst[[1]]$getGrua()
      # selektieren:
       dataFrame <- .self$FltrKFdataList.df[[tmpGrua]]
         blnMask <- rep(TRUE,  times = nrow(dataFrame))
        aselClns <- list()
      #
      for (tmp_asel in AselObj.lst) {
           blnMask <- blnMask & tmp_asel$select(dataFrame)
          aselClns <- append(aselClns, tmp_asel$clone(JOR = TRUE))
      }
      # Intern abspeichern:
      .self$AnzSelections.int <- as.integer(.self$AnzSelections.int + 1)
      .self$SelectionList.df[[.self$AnzSelections.int]] <- list(ASELS = aselClns, MASK = blnMask)
      # Selektion zurueckgeben:
      return(.self$getSelda(Index = 0, META = FALSE, TPCST = TPCST))
    },
  # selex - Selektiert die Daten via uebergebener asel.rc-Objektliste sowie einem logischen Ausdruck:
  #     + GRUA wird nur fuer den typeCast() benoetigt - mehr dazu gleich:
  #     + Wird data = 'NULL' uebergeben, so wird in der Filterliste geschaut - dann muss jedes ASel in asel.lst
  #       dieselbe GRUA haben, die dann auch fuer den typeCast() benutzt wird ~ falls gewuenscht TPCST = TRUE.
  #     + Wird ein data.frame uebergeben, so wird eben GRUA fuer den typeCast benutzt.
  #     + Wird ein Integer uebergeben, so wird der entsprechende Selda genommen - und auch dessen GRUA! 
    selex = function(logex = "", asel.lst = list(), data = NULL, MASK = FALSE, TPCST = TRUE, GRUA = NA_character_) {
      # Zur Sicherheit zunaechst schauen, ob asel.lst ueberhaupt eine nichtleere Liste ist:
      # In hlpCheckASelArg() werden dann die Objekte nochmal weiter auf Korrektheit geprueft.
      if (class(asel.lst) != "list") {
        warning("asel.lst muss eine Liste sein ~ 'NULL' zurueckgegeben!")  
        return(NULL)
      } else if (length(asel.lst) == 0) {
        warning("asel.lst ist leer ~ 'NULL' zurueckgegeben!")  
        return(NULL)
      }
      # Nun logex konvertieren und auf Fehler testen:
      logex <- aice_helper_selex_logex_conv(logex = logex, lgt = length(asel.lst), tok = "MSK")
      if (is.null(logex)) {
        warning("Die selektionsargumente waren fehlerhaft ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      # Keine Daten und kein Integer uebergeben: 
      if (!(class(data) %in% c("data.frame", "numeric", "integer"))) {
        if (!is.null(data)) {
          warning("Ungueltiges Datenargument uebergeben ~ 'NULL' angenommen!", immediate. = TRUE) 
        }
        if (!.self$DataLoaded.log) {
          warning("aice.rc$selex: Keine Daten uebergeben und keine Daten geladen, die selektiert werden koennen ~ 'NULL' zurueckgegeben!")
          return(NULL)
        }
        #          die GRUA in asel.lst muss dann konsistent sein   ------------------
        if (is.null(.self$hlpCheckASelArg(asel.lst, INVERT = FALSE, DoGruaCheck = TRUE))) {
          # Entsprechende Warnmeldungen werden bereits von "hlpCheckASelArg()" generiert:
          return(NULL) 
        }
        ## Wenn alles paast:
        # GRUA fuer typeCast() und Filterliste setzen:
          GRUA <- asel.lst[[1]]$getGrua()
        # Daten aus der Filterliste holen:
          data <- .self$FltrKFdataList.df[[GRUA]]
          message(paste0("Keine Daten uebergeben ~ auf Filterliste '",GRUA,"' zurueckgegriffen."))
      # Daten sollen aus Seldas geholt werden:
      } else if (class(data) %in% c("numeric", "integer")) {
        # Daten holen:
        INDEX <- data
        data <- .self$getSelda(Index = INDEX, META = FALSE, TPCST = FALSE) |> supMsg()
        if (is.null(data)) {
          # Spezifische Warnmeldungen produziert schon getSelda():
          message("aice.rc$selex: Fehler in getSelda() ~ keine Daten gefunden ~ 'NULL' zurueck gegeben!")
          return(NULL)
        }
        # Nochmal die Metaliste, um GRUA zu extrahieren:
        metaList <- .self$getSelda(Index = INDEX, META = TRUE, TPCST = FALSE)
            GRUA <- metaList$ASELS[[1]]$getGrua()
      # Daten wurden uebergeben:
      } else if (class(data) == "data.frame"){
        # "data" soll durchselektiert werden ~ fuer typeCast() wird uebergebene GRUA genutzt:
                                                                   #-------------------
        if (is.null(.self$hlpCheckASelArg(asel.lst, INVERT = FALSE, DoGruaCheck = FALSE))) {
          # Entsprechende Warnmeldungen werden bereits von "hlpCheckASelArg()" generiert:
          return(NULL) 
        }
      }
      ## Ab hier sind GRUA die ASel-Liste valide:
      #  
      # Alle ASels durchselektieren und die Selektionsmasken verschaffen:
      MSK <- list()
      for (asel in asel.lst) {
        MSK <- append(MSK, list(.self$selectDirect(data = data, aselObjPth = asel, INVERT = FALSE, MASK = TRUE, TPCST = FALSE) |> supMsg()))
      }
      # Selektionsmaske gemaess logex ausrechnen:
      selMask <- eval(parse(text = logex))
      if (MASK) {
        # selMask zurueckgeben, falls FLAG entsprechend gesetzt:
        return(selMask) 
      } else {
        # Sonst selektieren und data.frame zurueckgeben:
        return(.self$selectMaskDirect(data = data, mask = selMask, TPCST = TPCST, GRUA = GRUA))
      }
    },
 #------------------------------------------------------------------------------
 # CHECKER/PRUEF-METHODEN: |
 #-------------------------
  # checkWrongs:  
  # ASel-Objekt als Ausgangspunkt:
  #    ~ gibt Liste der Kauffaelle, die die Selektion nicht erfuellen, zusammen mit 
  #      einer Selektionstabelle fuer jedes beteiligte JOR_ASel, sodass man sehen kann, 
  #      an welcher Stelle die Kriterien nicht erfuellt wurden.
  #    ~ benutzt checkPar
  # data: 
  #    ~ data.frame: Selektion aus dem uebergebenen data.frame 
  #    ~ NULL:       Selektion aus der Filterliste zur GRUA im ASel (falls gesetzt)
  #    ~ integer:    Selektion aus dem entsprechenden Selda
    checkWrongs = function(aselObjPth = NULL, data = NULL) {
      #
      aselObj <- .self$hlpCheckASel(aselObjPth, INVERT = FALSE)
      if(is.null(aselObj)) {
        # Warnmeldung bereit durch "hlpCheckASel()" generiert: 
        return(NULL)
      }
      #
      data <- .self$hlpCheckDataArg(data, aselObj)
      if (is.null(data)) {
        # Warnmeldung bereit durch "hlpCheckDataArg()" generiert: 
        return(NULL) 
      }
      # Zunaechst schauen, welche Kauffaelle die Selektion erfuellen und die entsprechende Selektionsmaske erhalten:
      blnSelect <- .self$selectDirect(data = data, aselObjPth = aselObj, INVERT = FALSE, MASK = TRUE, TPCST = FALSE) |> supMsg()
      #
      # Durch Invertieren der Maske und Direktselektion diejenigen Kauffaelle erhalten, die die Selektion NICHT erfuellen:
      df_wrongs <- .self$selectMaskDirect(data = data, mask = !blnSelect, TPCST = FALSE)
      if (nrow(df_wrongs) == 0) {
        message("Keine Fehlselektionen vorhanden ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      retList <- .self$checkPar(aselObjPth = aselObj, data = df_wrongs) |> supMsg()
      return(retList)
    },
  # checkPar - wendet checkSepas auf asleObjPth und seine JORs separate an und 
  #            gibt Liste mit den entsprechenden Tabelle zurueck. Unterasels ohne
  #            Sepas werden ignoriert - die Listennamen spezifizieren das zugehoerige
  #            Unterasel eindeutig: "node", "jor_i"
    checkPar = function(aselObjPth = NULL, data = NULL) {
      #
      aselObj <- .self$hlpCheckASel(aselObjPth, INVERT = FALSE)
      if(is.null(aselObj)) {
        # Warnmeldung bereit durch "hlpCheckASel()" generiert: 
        return(NULL)
      }
      #
      data <- .self$hlpCheckDataArg(data, aselObj)
      if (is.null(data)) {
        # Warnmeldung bereit durch "hlpCheckDataArg()" generiert: 
        return(NULL) 
      }
     ## Wir sammeln alle beteiligten ASels (JORs) in einer Liste und sortieren diejenigen aus, die 
      # keine Parameter enthalten - das sind entweder:
      #  + "jorNodes", die alles mit "FALSE" selektieren"
      #  + leere ASels mit Inversion = FALSE, die alles mit "TRUE" selektieren
      retList <- append(list(aselObj), aselObj$getJors())
         nAnz <- length(retList)
      # Tabellennamen erstellen:
                 nms <- paste("jor_", 0:(nAnz-1), sep="")
              nms[1] <- "node"
      names(retList) <- nms
      #
      valids <- c() 
      for (i in 1:nAnz) {
        if (retList[[i]]$getSepaCnt() >= 1) {
          valids <- c(valids, i)
          # Eintrag durch checkSepas-Tabelle ersetzen:
          retList[[i]] <- .self$checkSepas(aselObjPth = retList[[i]], data = data) |> supMsg()
        }
      }
      if (length(valids) == 0) {
        message("aice.rc$checkPar: Das asel.rc-Objekt enthielt effektiv keine Parameter ~ 'NULL' zurueckgegeben!")
        return(NULL) 
      } else {
        return(retList[valids])
      }
    },
  # checkSepas - Nimmt data.frame "data" und selektiert jeden Parameter des uebergebenen asel.rc-Objektes separat durch.
  #  ! Die Jor-Liste bleibt unberuecksichtigt !
  # Wird "data = NULL" uebergeben, so wird aus der entsprechenden Filterliste selektiert.
  # Es wird eine entsprechende Liste erstellt und zurueckgegeben, sodass man sehen kann, welche Selektionsparameter bei 
  # welchem Kauffal erfuellt bzw. nicht erfuellt gewesen sind.
  # Die Spaltennamen sind von der Form <KB>[<SepaIndex>]; und zwar zur Unterscheidung, falls man für eine KB mehrere 
  # Sepas festgelegt hat.
    checkSepas = function(aselObjPth = NULL, data = NULL) {
      #
      aselObj <- .self$hlpCheckASel(aselObjPth, INVERT = FALSE)
      if(is.null(aselObj)) {
        # Warnmeldung bereit durch "hlpCheckASel()" generiert: 
        return(NULL)
      }
      #
      data <- .self$hlpCheckDataArg(data, aselObj)
      if (is.null(data)) {
        # Warnmeldung bereit durch "hlpCheckDataArg()" generiert: 
        return(NULL) 
      }
      #
      nAnzPar <- aselObj$getSepaCnt()
      if (nAnzPar == 0) {
        warning("aice.rc$checkPar: Das asel.rc-Objekt enthielt keine Parameter ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      #
      retFrm <- subset(data, select = c("KFKZ"))
      if (aselObj$getInv()) {
                  invType <- data.frame(rep("|",nrow(retFrm)))
        colnames(invType) <- c("LogOp")
      } else {
                  invType <- data.frame(rep("&",nrow(retFrm)))
        colnames(invType) <- c("LogOp")
      }
      retFrm <- cbind(retFrm, data.frame(invType))
      #
      for (ind in (1:nAnzPar)) {
                 tmp_asel <- aselObj$reduce(ind)   # Inversionsflag wird vererbt
                 tmp_sepa <- tmp_asel$getSepaInd(1)
                    colnm <- paste0(tmp_sepa$Meta.lst$ID.lst$vKB[1],"[",ind,"]")
                  retMask <- .self$selectDirect(data = data, aselObjPth = tmp_asel, INVERT = FALSE, MASK = TRUE, TPCST = FALSE) |> supMsg()
                  selMask <- data.frame(retMask)
        colnames(selMask) <- c(colnm)
                   retFrm <- cbind(retFrm, selMask)
      }
      return(retFrm)
    },
  # checkData: per default werden alle GRUAs geprueft, und zwar in den gefilterten Kauffalldaten.
    checkData = function(GRUAS = NA_character_, FLTR = TRUE) {
      if (!all(meta_check_grua(GRUAS, TYPE = GSLABS))) {
        GRUAS <- GSLABS       
      }
      if (FLTR) {
        tmpData <- .self$FltrKFdataList.df
      } else {
        tmpData <- .self$KFdataList.df
      }
      for (grua in GRUAS) {
        .self$typeCast(tmpData[[grua]], GRUA = grua, NoEntryErrMsg = FALSE, SptErrMsg = FALSE, TPCST = TRUE)
      }
    },  
  # checkKataloge:
    checkKtgs = function(GRUAS = NA_character_, NoEntryErrMsg = TRUE, SptErrMsg = TRUE) {
      if (!all(meta_check_grua(GRUAS, TYPE = GSLABS))) {
        GRUAS <- GSLABS       
      }
      for (grua in GRUAS) {
        message(paste0("\nGRUA: <",grua,">"))
        .self$typeCast(.self$KFdataList.df[[grua]], GRUA = grua, NoEntryErrMsg = NoEntryErrMsg, SptErrMsg = SptErrMsg, TPCST = FALSE)
      }
    },
 #------------------------------------------------------------------------------
 # GETTER/PRINTER-METHODEN: |
 #-------------------------- 
  # getHauptkatalog:
    getHptKat = com_getHptKat,
  # getSonderkatalog:
    getSndKat = com_getSndKat,
  # get-Selektions-Maske- Gibt die boolsche Selektionliste zurueck, die sich auf den Index-Eintrag der FltrKFdataList.df - Liste bezieht
    getSelma = function(Index = 0) {
      retList <- getSelda(Index, META = TRUE)
      if (!is.null(retList)) {
        return(retList$MASK)
      } else {
        return(NULL)
      }
    },
  # getSelCnt - gibt die Anzahl der abgespeicherten Selektionsdaten ab:
    getSelCnt = function() {
      message(paste0("Anzahl der abgespeicherten Selektionen: ", .self$AnzSelections.int))
      return(.self$AnzSelections.int)
    },
  # getSelda - gibt die Index-te Selektion zurueck, bzw. die letzte wenn Index = 0 (oder kein Parameter) uebergeben: 
    getSelda = function(Index = 0, META = FALSE, TPCST = FALSE) {
      if (.self$AnzSelections.int == 0) {
        warning("aice.rc$getSelda: Keine Selektionen gespeichert ~ 'NULL'zurueckgegeben!")
        return(NULL)
      }
      if (Index == 0) { 
        Index <- .self$AnzSelections.int
      }
      if (!(1 <= Index && Index <= .self$AnzSelections.int)){
        warning(paste0("aice.rc$getSelda: Fehlerhafter Index ~ Wert muss zwischen 0 und ", .self$AnzSelections.int," liegen!"))
        return(NULL)
      }
      if (META) {
        return(.self$SelectionList.df[[Index]])
      } else {
        tmpGrua <- .self$SelectionList.df[[Index]]$ASELS[[1]]$getGrua()
        tmpRows <- which(.self$SelectionList.df[[Index]]$MASK)
        #
        message(paste0(length(tmpRows), " Kauffaelle selektiert."))
        retData <- .self$FltrKFdataList.df[[tmpGrua]][tmpRows,] 
        if (TPCST) {
          retData <- .self$typeCast(retData, tmpGrua)
        }
        return(retData)
      }
    },
  # prtSelda - gibt die letzte Selektion aus, falls '0' oder kein Parameter uebergeben; ansonsten entsprechend des Index:
    prtSelda = function(Index = 0, META = FALSE) {
      if (.self$AnzSelections.int == 0) {
        warning("aice.rc$prtSelda: Keine Selektionen gespeichert ~ 'NULL'zurueckgegeben!")
        return(NULL)
      }
      if (Index == 0) { 
        Index <- .self$AnzSelections.int
      } else if (!(1 <= Index && Index <= .self$AnzSelections.int)) {
        warning(paste0("aice.rc$prtSelda: Fehlerhafter Index ~ Wert muss zwischen 0 und ", .self$AnzSelections.int," liegen!"))
        return(NULL)
      }
      tmpGrua <- .self$SelectionList.df[[Index]]$ASELS[[1]]$getGrua()
      tmpRows <- which(.self$SelectionList.df[[Index]]$MASK)
      #
      message(paste0(length(tmpRows), " Kauffaelle selektiert."))
      #
      if (META) {
        print(paste0("Selektierte  Grundstuecksart: ", tmpGrua))
        print("---------------------------------------------------------------------------------------------------------------")
        print("Selektierte Zeilen:")
        print(tmpRows)
        print("---------------------------------------------------------------------------------------------------------------")
        print("Selektierte Kauffaelle:")
        print(.self$KFdataList.df[[tmpGrua]][tmpRows,]$KFKZ)
      } else {
        print(.self$KFdataList.df[[tmpGrua]][tmpRows,])
      }
    },
  # getKauffalldaten nach GRUA:
    getData  = function(GRUA = NA_character_, FLTR = TRUE, TPCST = FALSE) { 
      if (!.self$DataLoaded.log) {
        warning("aice.rc$getData: Keine Daten geladen, die zurueckgegeben werden koennen ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      if (!meta_check_grua(GRUA, TYPE = GSLABS)) {
        warning("aice.rc$getData: Keine gueltige GRUA uebergeben: 'bb', 'ei', 'ub', 'lf', 'gf', 'sf' ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      if (FLTR) {
        retData <- .self$FltrKFdataList.df[[GRUA]]
      } else {
        retData <- .self$KFdataList.df[[GRUA]]
      }
      if (TPCST) { retData <- .self$typeCast(retData, GRUA) }
      return(retData)
    },
  # getColInds - gibt die Spaltenpositionen im Datensatz der uebergebenen (entweder nur) KBs / (oder nur) IDs wieder:
    getColInds = function(vIKs = c(), GRUA = NA_character_) {
      if (!meta_check_grua(GRUA, TYPE = GSLABS)) {
        warning("aice.rc$getColInds: Keine gueltige GRUA uebergeben ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      if (is.null(vIKs)) {
        warning("aice.rc$getColInds: Kein Identifier uebergeben ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      #
      stat <- .self$chItoK(vIKs)
      if (is.null(stat)) { 
        return(NULL)
      } else if (stat) { 
        # Falls IDs, dann in KBs umrechnen:
        vIKs <- .self$IotoK(vIKs, GRUA)
      }
      #
      return(match(vIKs, colnames(.self$KFdataList.df[[GRUA]])))
    },
  # getElementeIDs nach GRUA (nur die, die auch im DS auftreten) bzw.im Hauptkatalog, falls Nichts angegeben:
    getElids = function(GRUA = NA_character_) {
      if (!meta_check_grua(GRUA, TYPE = GSLABS))  {
        warning("aice.rc$getElids: Keine gueltige GRUA uebergeben: 'bb', 'ei', 'ub', 'lf', 'gf', 'sf' ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      return(.self$ElemIdList.df[[GRUA]])
    }, 
 #------------------------------------------------------------------------------
 # SETTER-METHODEN: |
 #------------------
  # setKauffalldaten nach GRUA:       
  # CHTPCST ~ char-typecast 
    setData  = function(data = NULL, GRUA = NA_character_, FLTR = TRUE, CHTPCST = TRUE) { 
      if (!meta_check_grua(GRUA, TYPE = GSLABS)) {
        warning("aice.rc$setData: Ungueltige GRUA uebergeben: 'bb', 'ei', 'ub', 'lf', 'gf', 'sf' ~ Keine Aktion durchgefuehrt!")
      } else {
        if (CHTPCST) {
          data <- as.char(data) 
        }
        if (FLTR) {
          .self$FltrKFdataList.df[[GRUA]] <- data
        } else {
          .self$KFdataList.df[[GRUA]] <- data
        }
      }
    },
  # setFilter - die entsprechenden Kauffalldaten werden vorselektiert:
  #  BEACHTE: + Per default ("ADD = FALSE") wird der Filter komplett neu gesetzt (aus den Kauffalldaten heraus).
  #             Bei "ADD = TRUE" werden als Vorlage die gefilterten Daten verwendet, d.h., mehrfaches "Filter-Setzen"   
  #             mit "ADD = TRUE" mit unterschiedlichen ASels reduziert die "Filter-Daten" immer weiter.
  #           + Zum Resetten dann "rmvFltr()" benutzen.
  #           + EEs wird "abgebrochen", wenn das ASel keine Sepas enthaelt.
    setFltr = function(aselObjPth = NULL, INVERT = FALSE, ADD = FALSE) {
      # supMsg(), da in "hlpCheckASel()" nicht der Fall abgehandelt wird, dass
      # der Open-Dialog abgebrochen - und dann ein leeres ASel erzeugt wird.
      # Den Fall eines leeren ASele (ohne Sepas) wollen wir sowieso nicht haben:
      aselObj <- .self$hlpCheckASel(aselObjPth, INVERT = INVERT) |> supMsg()
      #
      if(is.null(aselObj)) {
        # Warnmeldung bereit durch "hlpCheckASel()" generiert (wir suppressen ja nur Messages): 
        return(invisible(NULL))
      } else if (aselObj$getSepaCnt() == 0) {
        # Wenn ASel leer ist, dann abbrechen:
        message("aice.rc$setFltr: Selektionsansatz enthielt keine Parameter ~ Keine Aktion durchgefuehrt!")
        return(invisible(NULL))
      }
      # Wenn GRUA festgelegt, dann einfach den Filter setzen:
      if (aselObj$checkGrua()) {
        grua <- aselObj$getGrua()
        if (!ADD) {
          .self$rmvFltr(GRUA = grua) |> supMsg()
        }
        message(paste0("[",grua,"]:"))
        .self$FltrKFdataList.df[[grua]] <- .self$select(aselObjPth = aselObj, INVERT = FALSE, TPCST = FALSE)
      } else {
        # Wenn keine GRUA festgelegt, dann Filter in allen GRUAs setzen via Selbstaufruf:
        for (grua in GSLABS) {
          aselObj$setGrua(grua)
          .self$setFltr(aselObjPth = aselObj, INVERT = FALSE, ADD = ADD)
        }
        message(".............................................")
        message("GRUA = 'NA' ~ Filter fuer alle GRUAs gesetzt.")
        aselObj$setGrua(NA_character_) |> supWrn() |> supMsg()
      }
    },
 #------------------------------------------------------------------------------
 # WEITERE DATEN-MANAGEMENT-METHODEN: |
 #------------------------------------
  # remove Filter - entfernt die gesetzten Filter:
  #                 GRUA =     NA:     alle Filter
  #                 GRUA = <grua>:     den <grua>-Filter
    rmvFltr = function(GRUA = NA_character_) {
      if (is.na(GRUA)) {
        .self$FltrKFdataList.df <- .self$KFdataList.df
        message("keine Filter gesetzt (alle Filter entfernt)")
      } else if (meta_check_grua(GRUA, TYPE = GSLABS)) {
        .self$FltrKFdataList.df[[GRUA]] <- .self$KFdataList.df[[GRUA]]
        message(paste0(GRUA, " - Filter entfernt."))
      } else {
        warning("aice.rc$rmvFltr: Ungueltige Eingabe: Keine Aktion durchgefuehrt!")
      }
    },
  # reduce - reduziert den Grunddatensatz via Selektion mit aselOb
    reduce = function(aselOb = NULL) {
      # Filter dem Grunddatensatz gleichsetzen:
      .self$rmvFltr(GRUA = NA_character_)
      # Filterdaten via aselOb reduzieren:
      .self$setFltr(aselOb)
      # Grunddatensatz dem Filterdatensatz gleichsetzen:
      .self$KFdataList.df <- .self$FltrKFdataList.df
      # Ein abschließendes ".self$rmvFltr()" kann man sich an dieser Stelle sparen.
    },
  # reset ~ Konstruktor aufrufen ~ alles neu laden:
    reset = function(loadData = TRUE) {
      .self$initialize(loadData = loadData)
    },
  # clear ~ alles purgen und Filter entfernen:
    clear = function() {
      .self$purge()
      .self$rmvFltr(GRUA = NA_character_)
    },
  # purge - Entfernt alle Selektionsdaten:
    purge = function() {
      .self$rmvSelda(vInd = c()) |> supMsg()
      message("aice.rc$purge: Alle Selektionen entfernt.")
    },  
  # rmvSelda() - Entfernt Selektionsdatum gemäß vInds:
    rmvSelda = function(vInd = c()) {
      if(.self$AnzSelections.int == 0) {
        message("Die Selektionsdatenliste ist bereits leer ~ keine Aktion durchgefuehrt!")
      } else if (is.null(vInd)) {
        .self$SelectionList.df   <- list()
        .self$AnzSelections.int  <- 0L
      } else {
        vInd <- .self$hlpFltrInd(vInd) |> supWrn()
        if (!is.null(vInd)) {
          .self$SelectionList.df   <- .self$SelectionList.df[-vInd]
          .self$AnzSelections.int  <- length(.self$SelectionList.df)
          message("Alle Selektionsdaten entfernt.")
        } else {
          warning("aice.rc$rmvSelda: Ungueltige Indizes uebergeben ~ keine Aktion durchgefuehrt!")
        }
      }
    },
  # chItoK ~ check ID to KB conversion neccessary?
    chItoK = com_chItoK, 
  # IotoK- "Umrechnung:"   ElemneteId  <->  Kurzbezeicnung
    IotoK = com_IotoK,
  # IKtoS - gibt den SP(selektionsparameter)-Typen zurueck, der zur uebergebenen ID bzw. Kurzbez. gehört:
    IKtoS = com_IKtoS,
  # typeCast - konvertiert die Spalten vom uebergebenen data.frame in den vis SPT (ELmenetekatalog) festgelegten Datentyp
  # Beachte:  Die Kauffallsaten werden von AICE per default als Strings geladen 
    typeCast = com_typeCast,
  # pickData - Extrahiert die zu vIKs (IDs oder KBs) gehoerigen Spalten aus "FltrKFdataList.df[[grua]]"  
    pickData = function(vIKs = c(), GRUA = NA_character_, FLTR = TRUE, TPCST = TRUE) {
      if (!meta_check_grua(GRUA, TYPE = GSLABS)) {
        warning("aice.rc$pickData: Keine GRUA uebergeben, in der selektiert werden soll ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      if (FLTR) {
        pckData <- .self$FltrKFdataList.df[[GRUA]]
      } else {
        pckData <- .self$KFdataList.df[[GRUA]]
      }
      .self$pick(dfrm = pckData, vIKs = vIKs, TPCST = TPCST, GRUA = GRUA)
    },
  # pickSelda:
  # Extrahiert die zu vIKs (IDs oder KBs) gehoerigen Spalten aus der dem Index entsprechenden
  # intern gespeicherten Selektion:
    pickSelda = function(vIKs = c(), Index = 0, TPCST = TRUE) {
      dfrm <- .self$getSelda(Index = Index, META = FALSE, TPCST = FALSE)
      meta <- .self$getSelda(Index = Index, META =  TRUE, TPCST = FALSE)
      return(.self$pick(dfrm = dfrm, vIKs = vIKs, TPCST = TPCST, GRUA = meta$ASEL$getGrua()))
    },
  # pick     Extrahiert die zu vIKs (IDs oder KBs) gehoerigen Spalten aus "dfrm" (data.frame)
  # Beachte: Werden IDs statt KBs uebergeben, so werden diese, falls GRUA = NA uebergeben,  
  #          allein aus dem "Hauptkatalog" umgerechnet; ansonsten aus dem entsprechenden Sonderkatalog.
  #          Per Default - (TYPECAST) TPCST = TRUE - werden die Spalten in ihren entsprechenden Datentypen umgewandelt (IotoS).
    pick = function(dfrm = NULL, vIKs = c(), TPCST = TRUE, GRUA = NA_character_) {
      if (!is.na(GRUA)) {
        if (!meta_check_grua(GRUA, TYPE = GSLABS)) {
          warning("aice.rc$pick: Keine gueltige GRUA uebergeben: 'bb', 'ei', 'ub', 'lf', 'gf', 'sf' ~ 'NULL' zurueckgegeben!")
          return(NULL)
        }
      }
      if (is.null(dfrm)) {
        warning("aice.rc$pick: Keine Daten uebergeben ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      #
      stat <- .self$chItoK(vIKs)
      # Wenn keine IDs/KBs uebergeben, dann alles casten/zurueckgeben:
      if (is.null(stat)) {
        if (TPCST) { dfrm <- .self$typeCast(dfrm, GRUA) }
        return(dfrm)
      }
      # Falls IDs, dann in KBs umrechnen:
      if (stat) { vIKs <- .self$IotoK(vIKs, GRUA) }
      # Spaltebindizes verschaffen:
          vInd <- match(vIKs, colnames(dfrm))
      vIndices <- vInd[which(!is.na(vInd))]
      if (length(vIndices) == 0) {
        warning("aice.rc$pick: Spalten nicht gefunden ~ 'NULL' zurueckgegeben!")
        return(NULL) 
      }
      if (!TPCST) {
        return(subset(dfrm, select = vIndices))
      } else {
        # Nun zunaechst typecasten, wobei Dopplungen in den Spaltennamen entfernt werden muessen, 
        # weil "subset(...)" sonst mehrfach auftretende Spaltennamen umbenennt ~ <KB>.<Nummer>
        vUnique <- unique(vIndices)
        vRelInd <- match(vIndices, vUnique)
        tpcstData <- subset(dfrm, select = vUnique) |> .self$typeCast(GRUA = GRUA, NoEntryErrMsg = TRUE, SptErrMsg = TRUE)    
        return(subset(tpcstData, select = vRelInd))
      }
    },
 #------------------------------------------------------------------------------
 # HELPER-METHODEN: |
 #------------------
  # hlpCheckSelaFilePathLoad
    hlpCheckDataFilePathLoad = aice_helper_check_Data_FilePath_Load,  
  # hlpCheckSelaFilePathWrite
    hlpCheckDataFilePathWrite = aice_helper_check_Data_FilePath_Write,
  # hlpCheckDataArg
  #   Wenn data = 'NULL', so wird geschaut, ob in aselObj eine GRUA hinterlegt ist, sodass
  #   dann "data" aus der Filterliste genommen und zurueckgegeben wird. Ist keine GRUA da, so wird 'NULL'
  #   zurueckgegeben.
  #   Wenn "data" ein Integer, so wird getSelda() bemueht.
  #   Wenn "data" nicht 'NULL' und kein Integer, so wird einfach "data" selbst zurueckgegeben.
    hlpCheckDataArg = function(data = NULL, aselObj = NULL) {
      if (is.null(aselObj)) {
        warning("Das uebergebene asel.rc-Argument war 'NULL' ~ 'NULL' zurueckgegeben!")
        return(NULL)
      }
      if (is.null(data)) {
        if (!.self$DataLoaded.log) {
          warning("Keine Daten uebergeben und keine Daten geladen, die selektiert werden koennen ~ 'NULL' zurueckgegeben!")
          return(NULL)
        }
        if (aselObj$checkGrua()) {
          message(paste0("Keine Daten uebergeben ~ auf Filterliste '",aselObj$getGrua(),"' zurueckgegriffen."))
          data <- .self$FltrKFdataList.df[[aselObj$getGrua()]]
        } else {
          warning("Keine Daten uebergeben und keine GRUA im ASel-Objekt festgelegt ~ 'NULL' zurueckgegeben!.")
          return(NULL)
        }
      } else if (class(data) %in% c("numeric", "integer")) {
        data <- .self$getSelda(Index = data, META = FALSE, TPCST = FALSE)
        # entsprechende Warnmeldunen kommen schon von getSelda()
        # "data" ist entsprechend 'Null', falls etwas schief gegangen ist.
      }
      return(data)
    },
  # hlpCheckASel
  #    Wird kein asel.rc-Objekt uebergeben, sondern 'NULL' oder ein Pfad,
  #    so wird entsprechend ein ASel-Objekt geladen und zurueckgegeben.
  #    ANdernfalls wird samt Warnmeldung 'NULL' zurueckgegeben.  
    hlpCheckASel = function(aselObjPth = NULL, INVERT = FALSE) {
      if (class(aselObjPth) == "AKS_Selektionsansatz") {
        message("AKS-Selektionsobjekt (asel.rc-Objekt) uebergeben.")
        retAselOb <- aselObjPth
      } else if (is.null(aselObjPth) | class(aselObjPth) == "character") {
        message("Kein AKS-Selektionsobjekt (asel.rc-Objekt) uebergeben.")
        if (is.null(aselObjPth)) {
          aselObjPth <- ""
        }
        retAselOb <- asel.rc$new(aselObjPth)
        # Inversionsflag setzen:
        retAselOb$setInv(INVERT)
      } else {
        warning("aice.rc$hlpCheckASel: Ungueltiger Parameter uebergeben ~ 'NULL' zurueckgegeben!")
        retAselOb <- NULL
      }
      return(retAselOb)
    },
  # hlpCheckASelArg
    hlpCheckASelArg = function(aselObjArg = NULL, INVERT = FALSE, DoGruaCheck = TRUE) {
      # Falls keine ASel-Liste, dann erstmal pruefen, ob geladen werden muss:
      if (class(aselObjArg) != "list") {
        # ASel checken:
        aselObj <- .self$hlpCheckASel(aselObjArg, INVERT = INVERT)
        # 
        if(is.null(aselObj)) {
          # Warnmeldung bereit durch "hlpCheckASel()" generiert: 
          return(NULL)
        }
        #
        if (!aselObj$checkGrua() & DoGruaCheck) {
          warning("aice.rc: Fehlende GRUA ~ keine Selektion durchgefuehrt ~ 'NULL' zurueckgegeben!")
          return(NULL) 
        } else {
            # Objekt in Form einer 1-elementigen Liste zurueckgeben:
            return (list(aselObj))
        }
      } else {
        # Falls Liste, dann pruefen, ob Liste leer ist:
        if (length(aselObjArg) == 0) {
          warning("aice.rc: Leere ASel-Liste uebergeben ~ keine Selektion durchgefuehrt ~ 'NULL' zurueckgegeben!")
          return(NULL) 
        }
        # message("AKS-Selektionsobjekt-Liste (asel.rc-Liste) uebergeben.")
        # Pruefen, ob alle Elemente ASel-Objekte mit der gleichen GRUA sind:
        gruas <- c()
        for (tmp_asel in aselObjArg) {
          if (class(tmp_asel) != "AKS_Selektionsansatz") {
            warning("aice.rc: ASel-Liste enthaelt ungueltige Objekte ~ keine Selektion durchgefuehrt ~ 'NULL' zurueckgegeben!")
            return(NULL)
          }
          if (!tmp_asel$checkGrua() & DoGruaCheck) {
            warning("aice.rc: ASel-Liste enthaelt Objekte ohne festgelegte GRUA ~ keine Selektion durchgefuehrt ~ 'NULL' zurueckgegeben!")
            return(NULL)
          }
          gruas <- c(gruas, tmp_asel$getGrua())
        }
        if (length(unique(gruas)) != 1 & DoGruaCheck) {
          warning("aice.rc: ASel-Liste enthaelt Objekte mit unterschiedlicher GRUA ~ keine Selektion durchgefuehrt ~ 'NULL' zurueckgegeben!")
          return(NULL)
        }
        return(aselObjArg)
      }
    },
  # hlpIsInRange
    hlpIsInRange = function(vInd) {
      return((1 <= vInd) & (vInd <= .self$AnzSelections.int))
    },
  # hlpFltrInd: filtere Indizes
    hlpFltrInd = function(vInd = c()) {
      retInd <- vInd[which(.self$hlpIsInRange(vInd))]
      if (length(retInd) >= 1) {
        return(retInd)
      } else {
        warning("aice.rc$hlpFltrInd: Index ausserhalb des Bereiches ~ 'NULL' zurueck gegeben.")
        return(NULL)
      }
    },
 #------------------------------------------------------------------------------
 # DATEI-METHODEN: |
 #-----------------
  # write to file FilterList - Selektionsdaten:
    wtfFltrList = function(fname = "FltrData", MERGE = TRUE, TPCST = FALSE) {
      tmpFltrList <- .self$FltrKFdataList.df
           LABELS <- GSLABS
      #
      if (MERGE) { 
        LABELS <- GLABS
         df_uf <- rbind(tmpFltrList[["ub"]], 
                        tmpFltrList[["lf"]],
                        tmpFltrList[["gf"]],
                        tmpFltrList[["sf"]])
         #
         tmpFltrList[["uf"]] <- df_uf        
      }
      # Ausgabe:
      for (label in LABELS) {
        path <- paste0(m_PathSelektionen,"/",fname,"_",label,".csv")
        .self$wtfData(data = tmpFltrList[[label]], fPath = path, GRUA = label, TPCST = TPCST, ENCOD = AKS_FILE_ENCODING)
      }
    },
  # write to file Selektionsdaten:
    wtfSelda = function(Index = 0, fPath = "", TPCST = FALSE) {
      data <- .self$getSelda(Index)
      #
      if(is.null(data)) {
        warning("aice.rc$wtfSelda: Fehlerhafte Parameter ~ keine Operation durchgefuehrt!")
      } else {
        retList <- .self$getSelda(Index, META = TRUE)
        .self$wtfData(data = data, fPath = fPath, GRUA = retList$ASEL$getGrua(), TPCST = TPCST, ENCOD = AKS_FILE_ENCODING) 
      }
    },
  # write to file - Daten:
    wtfData = function(data = NULL, fPath = "", GRUA = NA_character_, TPCST = TRUE, ENCOD = STD_FILE_ENCODING) {
      if (class(data) != "data.frame") {
        warning("aice.rc$wtfData: Keine Daten uebergeben ~ Keine Daten abgespeichert!")
        return(FALSE)
      }
      if (!meta_check_grua(GRUA, GSLABS)) {
        GRUA <- NA_character_
      }
      #------------
     fPath <- .self$hlpCheckDataFilePathWrite(fPath)
     if (is.na(fPath)) {
       message("Keine Daten abgespeichert!")
       return(invisible(FALSE))
     }
      if (TPCST) {
        tmpData <- .self$typeCast(data, GRUA)
        if (!is.null(tmpData)) {
          data <- tmpData
        }
      }
      if(!grepl(GRUA, fPath)) {
        aStr <- substr(fPath, 1, nchar(fPath)-4)
        fPath <-  paste0(aStr,"_",GRUA,".csv")
      }
      tryCatch(write.table(x = data,
                           file = fPath,
                           append = FALSE,
                           quote = TRUE,
                           sep = ";",
                           eol = "\n",
                           na = "",
                           dec = ",", 
                           col.names = TRUE,
                           row.names=FALSE,
                           #qmethod = "escape",
                           fileEncoding = ENCOD),
               error = function(e) {
                 message(e)
               })
      message("Selektionsansatz erfolgreich abgespeichert!")
    },
  # load from file - Daten:
    lffData = function(fPath = "", ENCOD = STD_FILE_ENCODING, TPCST = FALSE, GRUA = NA_character_) {
      #
      fPath <- .self$hlpCheckDataFilePathLoad(fPath)
      if (is.na(fPath)) {
        message("Keine Daten geladen!")
        return(invisible(FALSE))
      }
      df <- read.table(file =fPath,
                 colClasses = "character",
                 header = TRUE,
                 na.strings = "",
                 dec = ",",
                 sep = ";",
                 fill = TRUE,
                 fileEncoding = ENCOD)
      message(paste0("Daten erfolgreich geladen: ", nrow(df), " Kauffaelle (Datenzeilen)."))
      #
      if (TPCST) { 
        df <- .self$typeCast(df, GRUA) 
      }
      #
      return(df)
    }
  )
)
