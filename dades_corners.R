# =====================================================================================
# DADES DE CÒRNERS: football-data.co.uk
# =====================================================================================
# football-data.org (l'API dels resultats) no dona còrners al pla gratuït. Els còrners surten dels
# CSV gratuïts de football-data.co.uk (sense clau): un fitxer per lliga i temporada, amb
# HC / AC (còrners del local / visitant). Són fitxers de lliga: no inclouen copes, Europa ni amistosos.
# No hi ha la Champions League.
#
# Els fitxers descarregats es desen a dir_corners/ (p. ex. dades_corners/2627_SP1.csv):
#   - les temporades passades només es baixen una vegada,
#   - la temporada actual es torna a baixar a cada execució; si falla, es fa servir l'última desada.
# =====================================================================================

fonts_corners <- c(PD = "SP1", PL = "E0", SA = "I1", BL1 = "D1", FL1 = "F1", ELC = "E1")
dir_corners   <- "dades_corners"
fitxer_equivalencies <- "equivalencies_equips.csv"   # opcional: lliga,nom_csv,nom_api (per corregir a mà)

# 2026 -> "2627"
codi_temporada_corners <- function(any_inici) sprintf("%02d%02d", any_inici %% 100, (any_inici + 1) %% 100)

llegir_corners_csv <- function(fitxer) {
  x <- read.csv(fitxer, stringsAsFactors = FALSE, check.names = FALSE, encoding = "UTF-8",
                na.strings = c("", "NA"))
  names(x)[1] <- sub("^(\ufeff|\u00ef\u00bb\u00bf)", "", names(x)[1])
  necessaries <- c("Date", "HomeTeam", "AwayTeam", "FTHG", "FTAG", "HC", "AC")
  falten <- setdiff(necessaries, names(x))
  if (length(falten)) stop("Al fitxer de còrners hi falten columnes: ", paste(falten, collapse = ", "))
  x <- x[!is.na(x$HomeTeam) & x$HomeTeam != "", ]
  dia <- as.Date(x$Date, format = "%d/%m/%Y")
  curt <- !is.na(dia) & as.integer(format(dia, "%Y")) < 100     # dates amb any de dues xifres
  dia[curt | is.na(dia)] <- as.Date(x$Date[curt | is.na(dia)], format = "%d/%m/%y")
  data.frame(dia = dia, hora = if ("Time" %in% names(x)) x$Time else NA_character_,
             local = trimws(x$HomeTeam), visitant = trimws(x$AwayTeam),
             gols_local = suppressWarnings(as.numeric(x$FTHG)), gols_visitant = suppressWarnings(as.numeric(x$FTAG)),
             corners_local = suppressWarnings(as.numeric(x$HC)), corners_visitant = suppressWarnings(as.numeric(x$AC)),
             stringsAsFactors = FALSE)
}

# Retorna els partits amb còrners d'una lliga i temporada (o NULL si no n'hi ha).
descarregar_corners <- function(codi_csv, temporada, forcar = FALSE, dir = dir_corners) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  fitxer <- file.path(dir, paste0(temporada, "_", codi_csv, ".csv"))
  if (forcar || !file.exists(fitxer)) {
    url <- sprintf("https://www.football-data.co.uk/mmz4281/%s/%s.csv", temporada, codi_csv)
    tmp <- tempfile(fileext = ".csv")
    ok <- tryCatch({ download.file(url, tmp, quiet = TRUE, mode = "wb"); TRUE }, error = function(e) FALSE,
                   warning = function(w) FALSE)
    # Només es substitueix el fitxer desat si el nou es pot llegir bé
    if (ok && nrow(tryCatch(llegir_corners_csv(tmp), error = function(e) data.frame())) > 0)
      file.copy(tmp, fitxer, overwrite = TRUE)
    else message("No s'han pogut descarregar els còrners de ", url,
                 if (file.exists(fitxer)) " (es fa servir la còpia desada)" else "")
  }
  if (!file.exists(fitxer)) return(NULL)
  llegir_corners_csv(fitxer)
}

# ---------- Noms d'equips: football-data.co.uk -> football-data.org ----------
# Les dues fonts escriuen els noms diferent ("Ath Madrid" / "Club Atlético de Madrid").
# Es relacionen automàticament amb els partits ja jugats: dos partits de les dues fonts són el mateix
# si coincideixen el dia (hora de Londres) i el resultat. Cada coincidència és un "vot" per a la parella
# de noms del local i per a la del visitant; s'assigna cada nom al que té més vots (mínim 2), un a un.
# Si algun equip queda mal relacionat, es pot fixar a mà a equivalencies_equips.csv.
mapar_equips <- function(cp, jugats, lliga = NULL, equivalencies = NULL) {
  fixat <- character()
  if (!is.null(equivalencies) && nrow(equivalencies) > 0) {
    e <- equivalencies[is.null(lliga) | equivalencies$lliga == lliga, ]
    fixat <- setNames(e$nom_api, e$nom_csv)
  }
  if (nrow(cp) == 0 || nrow(jugats) == 0) return(fixat)
  a <- data.frame(dia = as.Date(format(jugats$data, tz = "Europe/London")),
                  gl = jugats$gols_local, gv = jugats$gols_visitant,
                  l_api = jugats$local, v_api = jugats$visitant, stringsAsFactors = FALSE)
  b <- data.frame(dia = cp$dia, gl = cp$gols_local, gv = cp$gols_visitant,
                  l_csv = cp$local, v_csv = cp$visitant, stringsAsFactors = FALSE)
  m <- merge(a, b, by = c("dia", "gl", "gv"))
  if (nrow(m) == 0) return(fixat)
  vots <- as.data.frame(table(csv = c(m$l_csv, m$v_csv), api = c(m$l_api, m$v_api)), stringsAsFactors = FALSE)
  vots <- vots[vots$Freq >= 2 & !vots$csv %in% names(fixat) & !vots$api %in% fixat, ]
  vots <- vots[order(-vots$Freq), ]
  mapa <- fixat
  for (i in seq_len(nrow(vots))) {
    if (vots$csv[i] %in% names(mapa) || vots$api[i] %in% mapa) next
    mapa[vots$csv[i]] <- vots$api[i]
  }
  mapa
}

# Posa als partits de còrners els noms de football-data.org. Els equips sense equivalència es
# queden amb el nom del CSV (els seus rivals no perden aquests partits).
preparar_corners <- function(cp, jugats, lliga = NULL, equivalencies = NULL) {
  if (is.null(cp) || nrow(cp) == 0) return(NULL)
  mapa <- mapar_equips(cp, jugats, lliga, equivalencies)
  api <- unique(c(jugats$local, jugats$visitant))
  sense <- setdiff(unique(c(cp$local, cp$visitant)), names(mapa))
  if (length(sense)) message("Còrners (", lliga, "): sense equivalència per a ", paste(sense, collapse = ", "))
  canvia <- function(x) ifelse(x %in% names(mapa), unname(mapa[x]), x)
  cp$local <- canvia(cp$local); cp$visitant <- canvia(cp$visitant)
  attr(cp, "sense_equivalencia") <- sense
  attr(cp, "mapa") <- mapa
  attr(cp, "api_sense_dades") <- setdiff(api, unname(mapa))
  cp
}

# Aplica els noms d'un mapa ja fet (per exemple, a la temporada anterior amb el mapa de l'actual)
aplicar_mapa <- function(cp, mapa) {
  if (is.null(cp) || nrow(cp) == 0) return(cp)
  canvia <- function(x) ifelse(x %in% names(mapa), unname(mapa[x]), x)
  cp$local <- canvia(cp$local); cp$visitant <- canvia(cp$visitant)
  cp
}