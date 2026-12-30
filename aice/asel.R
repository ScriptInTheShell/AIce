###########################################################################################################################
#
#  Copyright (c) 2026 Dr. Maximilian Hanusch / Landkreis Prignitz.
#  
#  All rights reserved. This software is not licensed for distribution, modification, 
#  or commercial use without explicit written permission from the author.
#
###########################################################################################################################
#-----------------------
# AKS-SELEKTIONSANSATZ | 
#----------------------
# Version:      1.1.1b-beta
# Author:       Dr. Maximilian Hanusch
# Maintainer:   Dr. Maximilian Hanusch  ~  "maximilian.hanusch@lkprignitz.de"
#
###########################################################################################################################
#
source("aice/functions/com_func/func_com_meta.R")
source("aice/functions/asel_func/func_asel_meta.R")
source("aice/asp.R")
#
###########################################################################################################################
#  ERLAEUTERUNGEN #
###########################################################################################################################
#
# Zu den Selektions-Logikregeln, siehe 
#               asp.R  ->  ERLAEUTERUNGEN  ->  LOGIKREGELN
#
###########################################################################################################################
###########################################################################################################################
#--------------------------------------------------------------------------------------------------------------------------
#  AKS-SELEKTIONSANSATZ.REFERENCE-CLASS  |
#-----------------------------------------
#
asel.rc <- setRefClass(
 # Name der RC-Klasse
 "AKS_Selektionsansatz", 
 #------------------------------------------------------------------------------
 #------------------------------------------------------------------------------ 
 # DATENFELDER |
 #-------------
  fields = list(
  #.............................................................................
  ## VARIABLEN_FUER_DEN_IMPORT_EINES_SELEKTIONSANSATZES:
   # Hauptsaechlich zu Wartungszwecken gedacht.
   # Dateipfad zum importierten Selektionsansatzes:
     ImpSelPath.chr = "character",
     # Dateiname des Selektionsansatz:
     ImpSelName.chr = "character",
   # Selektionsansatz.csv:
     ImpSel.df = "data.frame",
   # ImpSel.df gesplittet in: 
     ImpSelSplitList.df = "list", 
   # Anzahl der Teile
     nImpSS.int = "integer",
  #.............................................................................
  ## SELEKTIONSPARAMETER:
   # Soll nach der Selektion invertiert werden?
     Invert.log  = "logical",
   # GRUA die selektiert werden soll:    
     GruaSel.chr = "character",
   # Liste der Selektionsparameter-Objekte (asp.rc-Objekte):
     ObAsp.lst   = "list",
   # Anzahl Selektionsparameter-Objekte:
     nObAsp.int  = "integer",
  #.............................................................................
  ## JOR-ASelS: (JOR = join-or)
   # JOR-Liste - ODER - Selektionsverlinkte ASels  
     JOR.lst     = "list",
   # Anzahl der ODER - Selektionsverlinkten Asels
     nJOR.int    = "integer",
  #.............................................................................
  ## ELEMENTEKATALOGDATEN - wie in aice.rc:
   # Hauptkatalog:
     ElHptKTG.df = "data.frame",
   # Sonderkataloge:
     ElSndKtgList.df = "list"
  ),
 #------------------------------------------------------------------------------
 #------------------------------------------------------------------------------
 # METHODEN: |
 #-----------
  methods = list(
 #------------------------------------------------------------------------------
 # KONSTRUKTOR/DESTRUKTOR: |
 #-------------------------
  # KONSTRUKTOR:  wenn NULL ~ default  uebergeben, so wird leerer asel erzeugt
    #             wenn ""              uebergeben, so wird Selektionsansatz via Dateimanager-Benutzer-Auswahl geladen  
    #             wenn "<Pfad>"        uebergeben, so wird Selektionsansatz unter "<Pfad>" geladen.  
    #             wenn "<grua>"        uebergeben, so wird leerer asel mit GRUA = <grua> erzeugt  
    initialize = function(entry = NULL) {
      .self$ObAsp.lst       <- list()
      .self$nObAsp.int      <- 0L
      .self$Invert.log      <- FALSE
      .self$GruaSel.chr     <- NA_character_
      #
      .self$clearImpDat()
      #
      .self$JOR.lst  <- list()
      .self$nJOR.int <- 0L
      #
      .self$ElHptKTG.df     <- data.frame()
      .self$ElSndKtgList.df <- list()
      .self$loadKtgs(m_PathMetaDat)
      #
      # NULL und NA bewirken dasselbe:
      if (is.null(entry)) { entry <- NA_character_ }
      if (is.na(entry)) {
        .self$GruaSel.chr <- NA_character_    # redundant ~ aus Dokumentationszwecken
        message("asel.rc$init: Leeres asel.rc-Objekt erzeugt; keine GRUA festgelegt ~ nutze: asel$setGrua().")
      } else if (class(entry) == "character"){
        if (meta_check_grua(entry, TYPE = GSLABS)) {
          .self$GruaSel.chr <- entry
          message(paste0("asel.rc$init: Leeres asel.rc-Objekt erzeugt mit GRUA: '", entry, "'"))
        } else {
          # Wenn character aber keine GRUA, dann entweder "" (Open-Dialog) oder "<path>" (direkter Pfad)
          if(!.self$loadSela(entry)) {
            message("asel.rc$init: Leeres asel.rc-Objekt erzeugt; keine GRUA festgelegt ~ nutze: asel$setGrua().")
          }
        }
      } else {
        # Falls bspw. numerische Werte uebergeben ... .
        warning(paste0("asel.rc$init: Ungueltige Parameteruebergabe: ", entry))
        message("asel.rc$init: Leeres asel.rc-Objekt erzeugt; keine GRUA festgelegt ~ nutze: asel$setGrua().")
        .self$GruaSel.chr <- NA_character_    # redundant ~ nur aus Dokumentationszwecken
      }
    },
  # DESTRUKTOR:
    finalize = function() {
      # print("Aufruf des asel.rc Destruktors.")
    },
  # ELEMENTE-KATALOG-LOADER:  wegen Umfang in eine Datei ausgelagert:
    loadKtgs = com_load_ktgs,
  # AKS-SELEKTIONSANSATZ-LOADER:  wegen Umfang in eigene Datei ausgelagert (aice_func_load_sela.R)   
    loadSela = asel_load_sela,
  # SELEKTIONSTABELLEN-LOADER:  
    loadStab = function(SelPath = "", MERGE = TRUE) {
      if (!MERGE) {
        .self$clear() |> supMsg()
        message(paste0("GRUA zurueckgesetzt: '", .self$GruaSel.chr,"'"))
      }
      .self$ImpSelPath.chr <- .self$hlpCheckSelaFilePathLoad(SelPath) |> supMsg()
      if (!is.na(.self$ImpSelPath.chr)) {
        .self$ImpSel.df <- read.table(.self$ImpSelPath.chr,
                                      colClasses = "character",
                                      comment.char = "",
                                      header = TRUE,
                                      na.strings = "",
                                      dec = ",",  # obsolet wegen colClasses = "character"
                                      sep = ";",
                                      fill = TRUE,
                                      fileEncoding = STD_FILE_ENCODING)
        .self$merge(.self$ImpSel.df)
      }
    },
 #------------------------------------------------------------------------------
 # ELEMENTARE OPERATIONEN: |
 #-------------------------
  # select - liefert die zutreffenden Zeilenindices des uebergebenen Dataframes zurueck:
  # Zur NA-Liste tragen nur die Selektionselemente derjenigen Sepas bei, die KEIN Metakriterium ('!'/'=') enthalten.
  # Das JOR-Flag dient zur Sicherheit ~ falls jemand nach dem Verlinken "gewaltsam" die verlinkten ASels selbst verlinkt:
  #   Hier koennten sonst durch "Zirkelverlinkungen" Endlosschleifen in select auftreten.
    select = function(dataFrame = NULL, JOR = TRUE) {
      # duerfte nicht passieren, da bereits in aice.rc$select(...) abgefangen:
      if (is.null(dataFrame)) {
        return(NULL)
      }
      # Selektionsmasken initialisieren:
      blnJorSel  <- rep(FALSE, times = nrow(dataFrame))
      blnSelfSel <- rep(TRUE,  times = nrow(dataFrame))
      # Zunaechst die JORs durchselektieren:
      if (.self$nJOR.int > 0 & JOR) {
        for (i in 1:.self$nJOR.int) {
          blnJorSel <- blnJorSel | .self$JOR.lst[[i]]$select(dataFrame = dataFrame, JOR = FALSE)
        }
      }      
      # Eigene Kriterien durchselektieren:
      if (.self$nObAsp.int > 0) {
        # Schleife ueber die asp-Objekte:
        for (i in 1:.self$nObAsp.int) {
          # selektieren:
          blnSelfSel <- blnSelfSel & .self$ObAsp.lst[[i]]$select(dataFrame)
        }
      }
      # Wenn Inversionflag gesetzt, dann .self-Selektion invertieren (NAs bleiben NAs).
      blnSelfSel <- xor(.self$Invert.log, blnSelfSel)
      # Rueckgabe:
      return(blnSelfSel | blnJorSel)
    },
  # reduce - gibt ein Sepa-reduziertes ASel zurueck:
  #        + vInds enthaelt die Indizes der Sepas, die UEBRIG bleiben sollen.
  #        + Wenn 'NULL' uebergeben, dann wird geklont.
  #        + Die (redundanten) Import-Variablen:  ImpSelPath.chr - nImpSS.int  werden nicht kopiert.
  #        + Bei "JOR = TRUE" (default) wird die komplette JOR-Liste mitkopiert, bei FALSE wird sie ignoriert.
  #          Will man dezidiert ausduennen, so muss man das im Anschluss mit "ujor" machen.
  # Anmerkung ~ Warum benutze ich nicht die R5-class-standard-copy-Methoden, also
  #             asel.rc/asp.rc$copy(shallow = TRUE/FALSE):
  #   + asel.rc$copy(shallow = FALSE) scheint die enthaltenen asp.rc-Objekte nicht verlaesslich deep-zu-kopieren ... 
  #   + copys rufen "initialize" im default-Modus auf: 
  #     - bei asp.rc wird dann ".self$convert" aufgerufen, sodass ich das separieren muesste ~ was ich aber nicht will. 
    reduce = function(vInds = c(), JOR = TRUE) {
      if (!is.null(vInds)) {
        # Wenn nicht 'NULL' uebergeben, dann ungueltige Indizes herausfiltern:
        vInds <- .self$hlpFltrInd(vInds) |> supMsg()
        # Falls nichts uebrig bleibt, dann war die Eingabe komplett sinnlos, und es wird NULL zurueckgegeben.
        if (is.null(vInds)) {
          warning(paste0("asel.rc$reduce: Es werden nur Indizes beruecksichtigt, die zwischen ", 1 ," und ",.self$nObAsp.int , " liegen ~ 'NULL' zurueckgegeben!"))
          return(NULL)
        }
      } else {
        # Wenn 'NULL' uebergeben, dann klonen ~ alle Indizes:
        if (.self$nObAsp.int > 0) {
          vInds <- 1:.self$nObAsp.int
        }
        # Beachte: Falls ".self$nObAsp.int == 0" war, dann ist jetzt vInds == 'NULL'.
      }
      # Neues ASel erschaffen, und Metadaten kopieren:
      # Copy on modify hier unschaedlich:
            ret_asel <- asel.rc$new(NULL) |> supMsg()
        ret_asel$setGrua(.self$getGrua()) |> supMsg() 
          ret_asel$setInv(.self$getInv()) |> supMsg()
      # Sepa-Liste kopieren:
      # In folgender Form wird tatsaechlich eine echte Kopie der ObAsp.lst erstellt:
      # Kopiert" man die ObAsp.lst via "<-", so werden die asp-Objekten nicht 
      # wirklich kopiert - zwar verhalten sich die Objekte dann bei updtSepa() wie 
      # getrennte Objekte, aber bei brute-force-Zuweisungen in den Felder nicht mehr so sehr ... .
      # Man koennte hier convert aus asp.rc$initialize rausnehmen, und dann asp.rc$copy(...) benutzen;
      # das will ich aber nicht.
      if (!is.null(vInds)) {
        for (ind in vInds) {  
          tmpKB       <- .self$ObAsp.lst[[ind]]$Meta.lst$ID.lst$vKB[1]
          tmpInputStr <- .self$ObAsp.lst[[ind]]$Meta.lst$PrtSTR
          #
          ret_asel$addSepa(tmpKB, tmpInputStr) |> supMsg()
        }
      }
      # JOR-Liste uebernehmen/kopieren, falls gewuenscht:
      if(JOR & .self$nJOR.int > 0) {
        ret_asel$jor(.self$JOR.lst, prtGrTab = FALSE)
      }
      return(ret_asel)
    },
  # clone - gibt einen Klon des .self-ASels zurueck (ohne die Loader-Variablen):
  #         Bei "JOR = TRUE" wird auch die JOR-Liste mitkopiert.
    clone = function(JOR = TRUE) {
      return(.self$reduce(vInds = c(), JOR = JOR))
    },
  # merge - Ungeachtet der GRUAs:  
  # - asel.rc-Objekt:   Fuegt die Sepas/JORs von aselObj den Eigenen hinzu, wenn SEPA/JOR als 'TRUE' uebergeben (default).
  # - data.frame:       Pro Spalte ~ ein Sepa mit KB = Spaltenname  sowie Ge-#-derte Zeileneintraege
  # Generell werden alle (sowieso redundanten) Import-Daten geloescht.
  # Generell werden wie in clone und ujor saubere Kopien der SEPAs bzw. der JORs des uebergebenen Objektes erzeugt.
    merge = function(Obj = NULL, SEPA = TRUE, JOR = TRUE) {
      # Mehrere Objekte als Liste uebergeben?:
      if(class(Obj) == "list") {
        # Liste leer?:
        if (length(Obj) == 0) { 
          message("Leere Liste uebergeben ~ keine Aktion durchgefuehrt!")
        } else {
        # Wenn Liste nicht leer, dann für jedes Listenobjekt separate "merge" aufrufen.
          for (obj in Obj) {
            .self$merge(Obj = obj, SEPA = SEPA, JOR = JOR) |> supMsg()
          }
          message(paste0("Aktuelle Anzahl SEPAs: ", .self$getSepaCnt()))
          message(paste0("Aktuelle Anzahl JORs:  ", .self$getJorCnt()))
        }
      } else {
        # Wenn keine Liste uebergeben ~ zunaechst schauen, ob Obj die richtige Klasse hat: 
        if (!(class(Obj) %in% c("AKS_Selektionsansatz", "data.frame"))) {
          message("asel.rc$merge: Kein gueltiges Objekt uebergeben (asel.rc-Objekt oder data.frame) ~ keine Aktion durchgefuehrt!")
        } else {
          if (class(Obj) == "AKS_Selektionsansatz") {
            if (!meta_cmp_gruas(.self$getGrua(SILENT = TRUE), Obj$getGrua(SILENT = TRUE))) {
              warning(paste0("asel.rc$merge: Unterschiedliche Grundstücksarten: .self hat GRUA '", .self$getGrua(SILENT = TRUE)," (beibehalten)' | Integrand hat GRUA '", Obj$getGrua(SILENT = TRUE),"' (ignoriert)"))
            }
            if (JOR & Obj$getJorCnt() > 0) {
              .self$jor(Obj$getJors(), prtGrTab = FALSE) |> supMsg()
            }
            if (SEPA & Obj$getSepaCnt() > 0) {
              for (ind in 1:Obj$getSepaCnt()) {  
                tmpKB       <- Obj$ObAsp.lst[[ind]]$Meta.lst$ID.lst$vKB[1]
                tmpInputStr <- Obj$ObAsp.lst[[ind]]$Meta.lst$PrtSTR
                .self$addSepa(tmpKB, tmpInputStr) |> supMsg()
              }
            }
          } else if (class(Obj) == "data.frame") {
            #
            if (ncol(Obj) == 0 | nrow(Obj) == 0) {
              message("Uebergebenes 'data.frame' enthaelt keine Informationen ~ keine Selektionsparameter hinzugefuegt!")
            } else {  
              colNms <- colnames(Obj)
              for (col in colNms) {
                .self$addSepa(col, Obj[[col]]) |> supMsg()
              }
            }
          }
          .self$clearImpDat()    
          #
          message(paste0("Aktuelle Anzahl SEPAs: ", .self$getSepaCnt()))
          message(paste0("Aktuelle Anzahl JORs:  ", .self$getJorCnt()))
        }
      }
    },    
  # reset
    reset = function(entry = NULL) {
      .self$initialize(entry = entry)
    },
  # clear - löscht die JORListe, die SepaListe, die GRUA, und setzt das Inverisonsflag auf FALSE ~ "Nullselektion"
    clear = function() {
      .self$ujor(vInd = c(), prtGrTab = FALSE) |> supMsg()
      .self$purge(IdKb = NULL, JOR = FALSE) |> supMsg() # JOR=FALSE, da alle JORs durch "ujor" bereits entfernt.
      .self$setInv(FALSE)
      .self$setGrua(NA_character_)
    },
  # purge - alle SelektionsParameter entfernen, die IdKb beinhalten:
  # generell werden alle (sowieso redundanten) Import-Daten geloescht.
  # ALL=FALSE - die ID/KB wird gepurged:  alle Sepas, die die uebergeben ID/KB enthalten werden removed 
  # ALL=TRUE  - alle zugehoerigen Perioden (IDs|KBs) werden gepurged
  # Bei IdKb = 'NULL' werden einfach alle Sepas entfernt.
  # Bei  JOR = TRUE wird purge in selbiger Weise auch fuer alle JOR-ASels aufgerufen.
    purge = function(IdKb = NULL, ALL = FALSE, JOR = FALSE, MsgTok = ".self") {
      if (is.null(IdKb)) {
        .self$ObAsp.lst   <- list()
        .self$nObAsp.int  <- 0L
        #
        .self$clearImpDat()        
        #
        message(paste0(MsgTok, " ~ asel.rc$purge: ", "Alle Selektionsparameter entfernt."))
      } else {
        aspInds <- .self$findSepa(IdKb = IdKb, ALL = ALL) |> supMsg()
        if(!is.null(aspInds)) {
          .self$rmvSepa(aspInds)
        } else {
          message(paste0(MsgTok," ~ asel.rc$purge: Keine Eintraege gefunden ~ keine Aktion durchgefuehrt!"))
        }
      }
      if(JOR & .self$getJorCnt() > 0) {
        for (i in 1:.self$nJOR.int) {
          # Aufruf "purge" mit "JOR = FALSE", da die JOR-ASels per default selbst keine JORs enthalten sollen 
          # (werden auch beim an-jor-n uebergangen: 
          .self$JOR.lst[[i]]$purge(IdKb = IdKb, ALL = ALL, JOR = FALSE, MsgTok = paste0("JOR-Nr. ",i))
        }
      }
    },
  # clearImpDat - löscht die (sowieso redundanten) Import-Daten
    clearImpDat = function() {
      .self$ImpSelPath.chr     <- NA_character_
      .self$ImpSelName.chr     <- NA_character_ 
      .self$ImpSel.df          <- data.frame()
      .self$ImpSelSplitList.df <- list() 
      .self$nImpSS.int         <- 0L
    },
  # findSepa - Zu IdKb, ALLE Listeneintraege in ObAsp.lst zurueckgeben, die diese beinhalten.
    findSepa = asel_find_sepa,
  #
  # AKS_Syntax_Converter:
  #
  #   [A] numerische Felder:
  #    a] Sobald ein '<'<= auftaucht, wird ein '= # ' angefuegt:   
  #                 "X #  <B # Y"  ->  "= # X #  <B # Y"  
  #                 "X # <=B # Y"  ->  "= # X # <=B # Y"  
  #                 "X # <>B # Y"  ->  "= # X # <>B # Y"  
  #    b] Negationskonverter:  
  #                   <>A<>B<>C    ->  <>(A # B # C)
  #
  #   [B] To be continued ... 
  #
    AKS_Syntax_Converter = asel_aks_syntax_converter,
  # ----------
  # metamorph:  '!' | '='  ->  "ist belegt" | "nicht belegt", sortiert zudem Inkonsistenzen/Dopplungen aus
  # wird benutzt in asel$addSepa
  # [a] ist ein "ist belegt" vorhanden, so wird alles andere weggeworfen 
  # gilt [a] nicht:  ist ein Negationsanteil <>(...) vorhanden, so wird außer einem "nicht belegt" alles weggeworfen
  #                     bspw.:  = # <>(.....) # {...}  ->  = # <>(.....)   
    metamorph = asel_metamorph,
  # -------
  # addSepa - SelektionsParameter hinzufuegen ~ gibt den Index in ObAsp.lst zurueck | bei Fehler 0:
  # function(IdKb = NA, InputStr = "", pInd = 0)
  #               pInd = 0 :   Sepa wird ans Ende von ObAsp.lst angehaengt
  # 0 < pInd <= nObAsp.int :   ObAsp.lst[[pInd]] wird durch den neuen Sepa ersetzt
    addSepa = asel_add_sepa,
  # ---------
  # "wrapper"
    aksSepa = function(IdKb = NA, InputStr = "", pInd = 0) {
      .self$addSepa(IdKb, InputStr, pInd, AKS = TRUE)
    },
  # rmvSepa - remove Sepa - SelektionsParameter entfernen via Index:
    rmvSepa = function(vInd = c()) {
      RMV <- TRUE
      if (.self$nObAsp.int == 0) { 
        message("Die Selektionsparameterliste ist leer.")
        RMV <- FALSE
      }
      # Auftreten von Infinity abchecken:
      Infs <- which(vInd == Inf)
      if (length(Infs) >= 1) {
        if (.self$hlpIsInRange(vInd[1]) & vInd[2] == Inf) {
          vInd <- vInd[1]:.self$nObAsp.int
        } else {
          warning(paste0("asel.rc$rmvSepa: Das Unendlichkeitssymbol muss in der Form c(Index, Inf, ...) benutzt werden, mit '<Index>' zwischen ", 1 ," und ",.self$nObAsp.int , ".\n  Keine Aktion durchgefuehrt!"))
          RMV <- FALSE
        }
      }
      vInd <- .self$hlpFltrInd(vInd) |> supMsg()
      if (is.null(vInd)) {
        warning(paste0("asel.rc$rmvSepa: Es werden nur Indizes beruecksichtigt, die zwischen ", 1 ," und ",.self$nObAsp.int , " liegen ~ Keine Aktion durchgefuehrt!"))
        RMV <- FALSE
      }
      if(RMV) {
         .self$ObAsp.lst <- .self$ObAsp.lst[-vInd]
        .self$nObAsp.int <- length(.self$ObAsp.lst)
        message(paste0("Die folgenden Selektionsparameter wurden entfernt: ", paste(vInd, collapse = ",")))
      }
    },
  # update Sepa - ersetzt den Inhalt von ObAsp.lst[[pInd]] via InputStr:  
    updtSepa = function(pInd = 0, InputStr = "") {
      if(.self$nObAsp.int == 0) { 
        message("Die Selektionsparameterliste ist leer ~ Keine Aktion durchgefuehrt!")
      } else if (!.self$hlpIsInRange(pInd)) {
        warning(paste0("asel.rc$updtSepa: Index muss zwischen ", 1 ," und ",.self$nObAsp.int , " liegen. ~ Keine Aktion durchgefuehrt!"))
      } else {
        tmpKB <- .self$ObAsp.lst[[pInd]]$Meta.lst$ID.lst$vKB[1]
        .self$addSepa(tmpKB, InputStr, pInd)
      }
    },
 #------------------------------------------------------------------------------
 # GETTER-METHODEN: |
 #------------------
  # getHauptkatalog:
    getHptKat = com_getHptKat,
  # getSonderkatalog:
    getSndKat = com_getSndKat,
  # getGrua - die Grundstuecksart zurueckgeben, die aktuell selektiert wird: 
    getGrua = function(SILENT = FALSE) {
      if (!.self$checkGrua()) {
        if (!SILENT) {
          message("Noch keine GRUA festgelegt: 'bb', 'ei', 'ub', 'lf', 'gf', 'sf'")
        }
        if (!is.na(.self$GruaSel.chr)) {
          warning(paste0("asel.rc$getGrua: Wert war ungueltig: '",.self$GruaSel.chr,"', ~ wurde nun auf 'NA' gesetzt."))
          .self$setGrua(NA_character_)          
        }
      }
      return(.self$GruaSel.chr)
    },
  # checkGrua - return:  FALSE, falls keine GRUA festgelegt; ansonsten TRUE
    checkGrua = function() {
      return(meta_check_grua(.self$GruaSel.chr, TYPE = GSLABS))
    }, 
  # getSplitlist - Splitlist zurueckgeben
    getSplitList = function() {
      return(.self$ImpSelSplitList.df)
    },
  # getSela - Selektionsansatz zurueckgeben, "printen" falls print = TRUE
    getSela = function() {
      return(.self$ObAsp.lst)
    },
  # get Sepa nach Index
    getSepaInd = function(Index) {
      if (.self$hlpIsInRange(Index)) {
       return(ObAsp.lst[[Index]])
      }
    },
  # get Sepa nach ID|KB
    getSepaIK = function(IdKb, ALL = FALSE) {
      aspInds <- .self$findSepa(IdKb, ALL)
      if (is.null(aspInds)) {
        message(paste0(IdKb, ": ", "Kein Selektionsparameter zugeordnet!"))
      } else {
        retList <- ObAsp.lst[aspInds]
        return(retList)
      }
    },
  # getSepaCnt - Anzahl der Selektionsparameter:
    getSepaCnt = function() {
      return(.self$nObAsp.int)
    },
  # getInv - get-InversionFlag
    getInv = function(PRT = FALSE) {
      if (PRT) {
        print("-------------------")
        print(paste0("INVERSION = ", .self$Invert.log, " |"))
        print("-------------------")
      } else {
        return(.self$Invert.log)
      }
    },
 #------------------------------------------------------------------------------
 # SETTER-METHODEN: |
 #------------------
  # set Inversion - set-Inversionflag - soll nach der Selektion alles invertiert werden?
    setInv = function(INV = FALSE, SILENT = TRUE) {
      if (INV %in% c(TRUE,FALSE)) {
        .self$Invert.log <- INV
        if (!SILENT) { 
          message(paste0("Inversionsflag gesetzt: '", INV, "'"))
        }
      } else {
        warning(paste0("asel.rc$setInv: Ungueltige Eingabe: '", INV, "' ~ Keine Aktion durchgefuehrt!"))
      }
    },
  # set Sepa-Inversion - soll mit dem inversen Sepa selektiert werden?  
    setSepaInv = function(pInd = 0, INVERT = FALSE) {
      if(.self$nObAsp.int == 0) { 
        message("Die Selektionsparameterliste ist leer ~ Keine Aktion durchgefuehrt!")
      } else if (!.self$hlpIsInRange(pInd)) {
        warning(paste0("ase.rc$setSepaInv: Index muss zwischen ", 1 ," und ",.self$nObAsp.int , "liegen ~ Keine Aktion durchgefuehrt!"))
      } else {
        .self$ObAsp.lst[[pInd]]$setInv(INVERT)
      }
    },
  # setGrua - die Grudstuecksart festlegen, auf die selektiert werden soll
    setGrua = function(GRUA = NA_character_) {
      UPDATE <-  TRUE
      if (is.na(GRUA)) {
        .self$GruaSel.chr <- NA_character_
      } else if (meta_check_grua(GRUA, TYPE = GSLABS)) {
        .self$GruaSel.chr <- GRUA
      } else {
        warning("asel.rc$setGrua: Ungueltige GRUA uebergeben: NA, 'bb', 'ei', 'ub', 'lf', 'gf', 'sf' - keine Aktion durchgefuehrt!")
        UPDATE <- FALSE
      } 
      if (UPDATE & .self$nObAsp.int >= 1) {
        for (i in 1:.self$nObAsp.int) {
          .self$updtSepa(i, .self$ObAsp.lst[[i]]$Meta.lst$PrtSTR) |> supMsg() 
        }
        message(paste0("GRUA festgelegt: '", .self$GruaSel.chr,"'"))
      }
    },
 #------------------------------------------------------------------------------
 # JOR-METHODEN: |
 #---------------
 # jorNode - ASel selbst wird gepurged (nicht die JORs), und das InversionFlag wird auf TRUE gesetzt.
 #           Damit liefert die Selektion mit .self selbst immer KEINEN Kauffall, sodass die Gesamtselektion 
 #           dann nur noch durch die JOR-Asels bestimmt wird (ODER-Verknüpfung). 
 #         - Wird "GRUA != NA" uebergeben, so wird die .self-GRUA auf grua geupdated. 
   jorNode = function(GRUA = NA_character_) {
     if (!is.na(GRUA)) {
       .self$setGrua(GRUA)
     } 
     .self$purge(IdKb = NULL, JOR = FALSE) |> supMsg()
     .self$setInv(TRUE)
   },
 # getJorCnt - get Anzahl der JORs:
   getJorCnt = function() {
     return(.self$nJOR.int)
   }, 
 # getJors - get JOR-Liste:
 #   !!!Beachte, dass keine Kopien zurueckgegeben werden. 
   getJors = function() {
     return(.self$JOR.lst)
   },
 # jor (join-or) ~ fuegt die uebergebenen ASels der JOR-Liste hinzu.
 # Genauer:
 #  - Diese werden geklont und ge-unjor't, und dann hinzugefuegt.
 #  - Per default wird ("prtGrTab = TRUE") eine Liste der GRUAs von .self und aller JOR-ASels ausgegeben.
 #    Dies dient der Uebersicht ~ beim selektieren wird kompromisslos die GRUA von .self verwendet - 
 #    eben auch fuer die ange-JOR-ten ASels
   jor = function(Obj = NULL, prtGrTab = TRUE) {
     # default? ~ nur Tabelle ausgeben:
     if (is.null(Obj)){
       if (prtGrTab) {
         .self$prtGruaTab()
       }
       # Mehrere Objekte als Liste uebergeben?:
     } else if(class(Obj) == "list") {
       # Liste leer?:
       if (length(Obj) == 0) { 
         message("asel.rc$jor: Leere Liste uebergeben ~ keine Aktion durchgefuehrt!")
         # Liste nicht leer:
       } else {
         # Für jedes Listenobjekt separate "jor" aufrufen:
         for (obj in Obj) {
           .self$jor(Obj = obj, prtGrTab = FALSE) |> supMsg()
         }
         # Am Ende GruaTab ausgeben:
         if(prtGrTab) { 
           .self$prtGruaTab() 
         }
       }
       # Einzelnes Asel-Objekt uebergeben:
     } else if (class(Obj) == "AKS_Selektionsansatz") {
       # Uebergebenes ASel klonen:
       tmpASel <- Obj$clone() |> supMsg()
       # JOR-Liste des ASels loeschen:
       tmpASel$ujor(vInd = c(), prtGrTab = FALSE) |> supMsg()
       # ASel der eigenen JOR-Liste hinzufuegen:
       .self$JOR.lst  <- append(.self$JOR.lst, tmpASel)  
       .self$nJOR.int <- length(.self$JOR.lst)
       # Irgendwas Seltsames uebergeben:
     } else {
       message("asel.rc$jor: Kein gueltiges Objekt uebergeben ('NULL', asel.rc-Objekt bzw. Liste) ~ keine Aktion durchgefuehrt!")
     }
   },
 # ujor - un-jor ~ via vInd uebergebene JORs entfernen; bei "c()" alle löschen.
   ujor = function(vInd = c(), prtGrTab = TRUE) {
     if (.self$nJOR.int == 0) { 
       message("Die JOR-Liste ist bereits leer ~ keine Aktion durchgefuehrt!")
     } else if (is.null(vInd)) {
       # alle loeschen:
       .self$JOR.lst  <- list()
       .self$nJOR.int <- 0L
       message("JOR-Liste geleert.")
     } else {
       vInd <- .self$hlpJorFltrInd(vInd)
       if (is.null(vInd)) {
         warning(paste0("asel.rc$ujor: Es werden nur Indizes beruecksichtigt, die zwischen ", 1 ," und ",.self$nJOR.int , " liegen ~ Keine Aktion durchgefuehrt!"))
       } else {
         .self$JOR.lst  <- .self$JOR.lst[-vInd]
         .self$nJOR.int <- length(.self$JOR.lst)
         message(paste0("Die folgenden JORs wurden entfernt: ", paste(vInd, collapse = ",")))
       }
     }
     if (prtGrTab) {
       .self$prtGruaTab()
     }
   },
 #------------------------------------------------------------------------------
 # DATEN-MANAGEMENT-METHODEN: |
 #----------------------------
  # chItoK - # check ID / KB - prueft ob "vecIKs" richtig belegt; und ob ID in KB umgerechnet werden muss: 
    chItoK = com_chItoK,
  # IotoK- "Umrechnung:"   ElementeId  <->  Kurzbezeicnung
    IotoK = com_IotoK,
  # IKtoS - gibt den SP(selektionsparameter)-Typen zurueck, der zur uebergebenen ID bzw. Kurzbez. gehört
    IKtoS = com_IKtoS,
  # ItoP - Nimmt ID, und gibt Periodenelemente-IDs/KBs zurueck:
  #   ID ~ Keine Periode:     gibt IMMER (ID,KB) zurueck
  #      - Hauptperioden-ID:  gibt IMMER IDs/KBs aller Periodenelemente zurueck
  #                           ----------------------
  #                           HID ~ Haupt-ID - Flag:
  #      - Unterperiode:      HID = FALSE (default) - es wird nur list(ID,KB) zurueckgegeben
  #                           - wird in "addSepa" benutzt  
  #                           HID = TRUE            - es werden alle assoziierten Periodenelemente rausgesucht
  #                           - wird in "findSepa" benutzt (im Falle ALL = TRUE)
     ItoP = com_ItoP,
 #------------------------------------------------------------------------------
 # HELPER-METHODEN: |
 #------------------
  # hlpCheckSelaFilePathLoad
    hlpCheckSelaFilePathLoad = asel_helper_check_Sela_FilePath_Load,
  # hlpCheckSelaFilePathWrite
    hlpCheckSelaFilePathWrite = asel_helper_check_Sela_FilePath_Write,
  # hlpIsJorNode
    hlpIsJorNode = function() {
     return((.self$nObAsp.int == 0) & .self$Invert.log) 
    },
  # hlpIsInRange
    hlpIsInRange = function(vInd) {
      return((1 <= vInd) & (vInd <= .self$nObAsp.int))
    },
  # hlpFltrInd - 0-llen werden ignoriert:
    hlpFltrInd = function(vInd = c()) {
      retInd <- vInd[which(.self$hlpIsInRange(vInd))]
      if (length(retInd) >= 1) {
        return(retInd)
      } else {
        message("asel.rc$hlpFltrInd: Indizes ausserhalb des Bereichs ~ 'NULL' zurueck gegeben!")
        return(NULL)
      }
    },
  # hlpJorIsInRange
    hlpJorIsInRange = function(vInd) {
      return((1 <= vInd) & (vInd <= .self$nJOR.int))
    },
  # hlpJorFltrInd - 0-llen werden ignoriert
    hlpJorFltrInd = function(vInd = c()) {
      retInd <- vInd[which(.self$hlpJorIsInRange(vInd))]
      if (length(retInd) >= 1) {
        return(retInd)
      } else {
        message("asel.rc$hlpJorFltrInd: Indizes ausserhalb des Bereichs ~ 'NULL' zurueck gegeben!")
        return(NULL)
      }
    },
 #------------------------------------------------------------------------------
 # PRINTER-METHODEN: |
 #-------------------
  # prtSela: Selektionsansatz in der Konsole ausgeben:
    prtSela = function() {
        symbol <- "-"
        if (.self$Invert.log) {
          symbol <- ""
        }
        print(paste0("------------------",symbol))
        print(paste0("INVERSION = ", .self$Invert.log, " |"))
        print(paste0("------------------",symbol))
        grua <- .self$getGrua(SILENT = TRUE)
        print(paste0("GRUA = ", grua, " |"))
        print("-----------")
      AnzSepas <- .self$getSepaCnt()
      nDez <- nchar(toString(AnzSepas))
      if (AnzSepas >= 1) {
        for (i in 1:AnzSepas) {
          print("~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~")
          print(paste0("Sepa Nr.: ", i, "/",AnzSepas, " |"))
          print(strrep("~",13 + nchar(toString(i)) + nDez))
          .self$ObAsp.lst[[i]]$prtAsp()
          cat("\n")
        }
      } else {
        message("Keine Selektionsparameter festgelegt!")
      }
    },
  # prtGruaTab - print GruaTable ~ GRUAs von .self und der JORs printen:
    prtGruaTab = function() {
      # GRUAs sammeln und ausgeben:
      cnms  <- c(".self |")            
      gruas <- c(paste0(.self$getGrua(SILENT = TRUE)," |"))
      if (.self$nJOR.int > 0) {
        for (i in 1:.self$nJOR.int) {
           cnms <- c(cnms,  paste0("jor",i))
          gruas <- c(gruas, paste0(.self$JOR.lst[[i]]$getGrua(SILENT = TRUE)))
        }
      }
      tmpdf <- data.frame(matrix(ncol = .self$nJOR.int + 1, nrow = 1))
      colnames(tmpdf) <- cnms
      tmpdf[1, ] <- gruas
      rownames(tmpdf) <- ""
      #
      cat("\n")
      print("Grua-Tab:")
      print(tmpdf)
      cat("\n")
    },
  # print - Jors ~ in der Konsole ausgeben:
    prtJors = function(vInd = c(), prtGrTab = TRUE) {
      # GRUAs von .self und der JORs printen, falls gewuenscht:
      if (prtGrTab) {
        .self$prtGruaTab()
      }
      # JORs ausgeben:
      if (.self$nJOR.int > 0) {
        if (is.null(vInd)) {
          vInd <- 1:.self$nJOR.int 
        } else {
          vInd <- .self$hlpJorFltrInd(vInd)
        }
        if (is.null(vInd)) {
          message(paste0("Es werden nur Indizes beruecksichtigt, die zwischen ", 1 ," und ",.self$nJOR.int , " liegen!"))
        } else {
          for (ind in vInd) {
            print(strrep("-",10 + nchar(toString(ind))))
            print(paste0("JOR-Nr. ", ind, " |"))             
            .self$JOR.lst[[ind]]$prtSela() 
          }
        }  
      } else {
        print("Die JOR-Liste ist leer.")
      }
    },
  # print Sepa nach Index
    prtSepaInd = function(Index) {
      if (.self$hlpIsInRange(Index)) {
        .self$ObAsp.lst[[Index]]$prtAsp()
      }
    },
  # print Sepa nach ID|KB
    prtSepaIK = function(IdKb, ALL = FALSE) {
      aspInds <- .self$findSepa(IdKb,ALL)
      if (is.null(aspInds)) {
        message(paste0(IdKb, ": ", "Kein Selektionsparameter zugeordnet!"))
      } else {
        for (ind in aspInds) {
          .self$ObAsp.lst[[ind]]$prtAsp()
        }
      }
    },
 #------------------------------------------------------------------------------
 # DATEIARBEIT-METHODEN: |
 #-----------------------
  # wtfSela: write to file Selektionsansatz:
    wtfSela = function(fPath = "") {
      if (.self$nObAsp.int == 0) {
        message("Das ASel-Objekt ist leer (Selektionsparameter vorhanden) ~ keine Aktion durchgefuehrt!")
        return(invisible(FALSE))  
      }
      if (.self$checkGrua()) {
        grua <- .self$getGrua()
      } else {
        message("Noch keine GRUA festgelegt ~ 'NA' angenommen.")
        grua <- NA_character_
      } 
                tmpdf <- data.frame(matrix(ncol = 4, nrow = .self$nObAsp.int + 2))
      colnames(tmpdf) <- c("Nummer", "Elementname", "Selektionsansatz", "Entschluesselung")
      #
      for (i in 1:.self$nObAsp.int) {
        #~ list(blnMTK = logical, ID.lst, SelaSTR = char, SPT = char) 
        tmpdf$Nummer[i]             <- .self$ObAsp.lst[[i]]$Meta.lst$ID.lst$vID[1] 
        tmpdf$Elementname[i]        <- .self$ObAsp.lst[[i]]$Meta.lst$ID.lst$vKB[1]
        tmpdf$Selektionsansatz[i]   <- .self$ObAsp.lst[[i]]$Meta.lst$PrtSTR 
        tmpdf$Entschluesselung[i]   <- "" 
      }
      tmpdf$Elementname[.self$nObAsp.int + 1]   <- "dummy"
      tmpdf$Elementname[.self$nObAsp.int + 2]   <- "AICE"
      #
      fPath <- .self$hlpCheckSelaFilePathWrite(fPath)
      if (is.na(fPath)) {
        message("Kein Selektionsansatz abgespeichert!")
        return(invisible(FALSE)) 
      }
      if(!grepl(grua, fPath)) {
        aStr <- substr(fPath, 1, nchar(fPath)-4)
        fPath <-  paste0(aStr,"_",grua,".csv")
      }
      tryCatch(write.table(x = tmpdf,
                           file = fPath,
                           append = FALSE,
                           quote = FALSE,
                           sep = ";",
                           eol = "\n",
                           na = "",
                           dec = ",", 
                           col.names = TRUE,
                           row.names=FALSE,
                           #qmethod = "escape",
                           fileEncoding = AKS_FILE_ENCODING),
               error = function(e) {
                message(e)
               })
      message("Selektionsansatz erfolgreich abgespeichert!")
    }
  )
)
