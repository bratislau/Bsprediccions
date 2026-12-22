# =====================================================================================
# CÒRNERS PER API: Highlightly (https://highlightly.net), pla gratuït Basic: 100 peticions al dia
# =====================================================================================
# La clau es llegeix de la variable d'entorn HIGHLIGHTLY_API_KEY (com FOOTBALL_API_KEY):
#   - al teu ordinador, al fitxer .Renviron:  HIGHLIGHTLY_API_KEY=la_teva_clau
#   - a GitHub, com a secret del repositori amb el mateix nom (i passat al workflow com a variable d'entorn).
# Sense clau, la web funciona igual només amb football-data.co.uk.
#
# Com es gasten les peticions:
#   1. Una vegada per competició: buscar l'id de la lliga a Highlightly (es desa a highlightly_lligues.csv).
#   2. Per a cada dia amb partits acabats sense còrners: 1 petició per llistar els partits d'aquella lliga i dia.
#   3. Per a cada partit: 1 petició d'estadístiques. Els còrners es desen a corners_api.csv i
#      aquell partit no es torna a demanar mai.
# Es demanen primer els partits més recents (són els que més pesen al model). Les peticions de cada
# dia es compten a corners_api_us.csv i no se'n fan més de limit_diari_api (per sota de les 100 del pla).
# =====================================================================================

url_highlightly  <- "https://soccer.highlightly.net"
limit_diari_api  <- 90          # marge respecte a les 100 diàries del pla gratuït
fitxer_corners_api     <- "corners_api.csv"
fitxer_corners_api_us  <- "corners_api_us.csv"
fitxer_lligues_api     <- "highlightly_lligues.csv"

# Competicions a Highlightly: país i noms possibles (es tria el que coincideix exactament)
lligues_highlightly <- list(
  PD  = list(pais = "Spain",   noms = c("La Liga", "LaLiga", "Primera Division", "Primera División")),
  PL  = list(pais = "England", noms = c("Premier League")),
  SA  = list(pais = "Italy",   noms = c("Serie A")),
  BL1 = list(pais = "Germany", noms = c("Bundesliga", "1. Bundesliga")),
  FL1 = list(pais = "France",  noms = c("Ligue 1")),
  ELC = list(pais = "England", noms = c("Championship", "EFL Championship")),
  CL  = list(pais = NA,        noms = c("UEFA Champions League", "Champions League"))
)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

hl <- new.env()
hl$clau    <- Sys.getenv("HIGHLIGHTLY_API_KEY")
hl$aturada <- FALSE          # passa a TRUE si l'API respon amb límit superat o clau incorrecta
hl$avis    <- NULL

api_corners_activa <- function() hl$clau != "" && !hl$aturada

carregar_estat_api <- function() {
  hl$cache <- if (file.exists(fitxer_corners_api))
    read.csv(fitxer_corners_api, stringsAsFactors = FALSE, encoding = "UTF-8",
             colClasses = c(lliga = "character", id = "numeric", id_api = "numeric",
                            corners_local = "numeric", corners_visitant = "numeric",
                            intents = "integer", ultim_intent = "character")) else
                              data.frame(lliga = character(), id = numeric(), id_api = numeric(), corners_local = numeric(),
                                         corners_visitant = numeric(), intents = integer(), ultim_intent = character(), stringsAsFactors = FALSE)
  hl$us <- if (file.exists(fitxer_corners_api_us))
    read.csv(fitxer_corners_api_us, stringsAsFactors = FALSE, colClasses = c(dia = "character", peticions = "integer")) else
      data.frame(dia = character(), peticions = integer(), stringsAsFactors = FALSE)
  hl$lligues <- if (file.exists(fitxer_lligues_api))
    read.csv(fitxer_lligues_api, stringsAsFactors = FALSE, colClasses = c(lliga = "character", id_api = "numeric", nom = "character")) else
      data.frame(lliga = character(), id_api = numeric(), nom = character(), stringsAsFactors = FALSE)
}

desar_estat_api <- function() {
  write.csv(hl$cache[order(hl$cache$lliga, hl$cache$id), ], fitxer_corners_api, row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(tail(hl$us[order(hl$us$dia), ], 60), fitxer_corners_api_us, row.names = FALSE)
  write.csv(hl$lligues, fitxer_lligues_api, row.names = FALSE, fileEncoding = "UTF-8")
}

avui_utc <- function() format(Sys.time(), "%Y-%m-%d", tz = "UTC")
peticions_avui <- function() sum(hl$us$peticions[hl$us$dia == avui_utc()])

peticio_hl <- function(cami, query = list()) {
  if (!api_corners_activa()) stop("API de còrners no disponible")
  if (peticions_avui() >= limit_diari_api) stop("Límit diari de peticions de còrners assolit")
  r <- httr::GET(paste0(url_highlightly, cami), query = query,
                 httr::add_headers(`x-rapidapi-key` = hl$clau), httr::timeout(30))
  avui <- avui_utc()
  if (avui %in% hl$us$dia) hl$us$peticions[hl$us$dia == avui] <- hl$us$peticions[hl$us$dia == avui] + 1L
  else hl$us <- rbind(hl$us, data.frame(dia = avui, peticions = 1L))
  codi <- httr::status_code(r)
  if (codi %in% c(401, 403, 429)) {
    hl$aturada <- TRUE
    hl$avis <- sprintf("Highlightly ha respost %d (%s)", codi,
                       if (codi == 429) "límit de peticions" else "clau no vàlida o sense accés")
    stop(hl$avis)
  }
  if (codi != 200) stop("Error de l'API de còrners: ", codi)
  jsonlite::fromJSON(httr::content(r, "text", encoding = "UTF-8"), simplifyVector = FALSE)
}

# ---------- Id de cada competició a Highlightly (només es busca una vegada) ----------
id_lliga_api <- function(codi) {
  i <- match(codi, hl$lligues$lliga)
  if (!is.na(i)) return(hl$lligues$id_api[i])
  cfg <- lligues_highlightly[[codi]]
  if (is.null(cfg)) return(NA)
  q <- if (is.na(cfg$pais)) list(leagueName = cfg$noms[1]) else list(countryName = cfg$pais)
  d <- peticio_hl("/leagues", c(q, list(limit = 100)))
  ll <- d$data %||% list()
  noms <- vapply(ll, function(x) x$name %||% "", character(1))
  tria <- which(tolower(noms) %in% tolower(cfg$noms))[1]
  if (is.na(tria)) {
    message("Highlightly: no trobo ", codi, " (lligues trobades: ", paste(head(noms, 15), collapse = ", "), ")")
    return(NA)
  }
  hl$lligues <- rbind(hl$lligues, data.frame(lliga = codi, id_api = as.numeric(ll[[tria]]$id), nom = noms[tria]))
  as.numeric(ll[[tria]]$id)
}

# ---------- Partits d'una lliga en un dia (data UTC) ----------
llistar_partits_api <- function(id_lliga, dia) {
  d <- peticio_hl("/matches", list(leagueId = id_lliga, date = format(dia), limit = 100))
  m <- d$data %||% list()
  if (length(m) == 0) return(data.frame())
  gols <- function(s) { n <- suppressWarnings(as.numeric(regmatches(s, gregexpr("[0-9]+", s))[[1]])); if (length(n) >= 2) n[1:2] else c(NA, NA) }
  do.call(rbind, lapply(m, function(x) {
    g <- gols(x$state$score$current %||% "")
    data.frame(id_api = as.numeric(x$id), local = x$homeTeam$name %||% NA, visitant = x$awayTeam$name %||% NA,
               id_local = as.numeric(x$homeTeam$id %||% NA), id_visitant = as.numeric(x$awayTeam$id %||% NA),
               gols_local = g[1], gols_visitant = g[2], stringsAsFactors = FALSE)
  }))
}

# ---------- Còrners d'un partit ----------
corners_partit_api <- function(id_api, id_local, id_visitant) {
  d <- peticio_hl(paste0("/statistics/", id_api))
  equips <- if (!is.null(d$data)) d$data else d
  if (length(equips) < 2) return(c(NA, NA))
  valor <- function(eq) {
    s <- eq$statistics %||% list()
    noms <- tolower(vapply(s, function(x) x$displayName %||% "", character(1)))
    i <- which(noms %in% c("corner kicks", "corners", "corner"))[1]
    if (is.na(i)) i <- which(grepl("corner", noms) & !grepl("conced|against", noms))[1]
    if (is.na(i)) NA else suppressWarnings(as.numeric(s[[i]]$value))
  }
  ids <- vapply(equips, function(e) as.numeric(e$team$id %||% NA), numeric(1))
  iL <- match(id_local, ids); iV <- match(id_visitant, ids)
  if (is.na(iL) || is.na(iV)) { iL <- 1; iV <- 2 }   # si no hi ha ids, l'ordre és local, visitant
  c(valor(equips[[iL]]), valor(equips[[iV]]))
}

# Nom simplificat per comparar equips de les dues APIs ("Club Atlético de Madrid" ~ "Atletico Madrid")
nom_simple <- function(x) {
  x <- tolower(iconv(x, to = "ASCII//TRANSLIT"))
  x <- gsub("[^a-z0-9 ]", " ", x)
  x <- gsub("\\b(fc|cf|afc|sc|ac|as|ssc|ss|us|club|de|del|la|the|calcio|cd|ud|rcd|sd|ca|sv|vfb|vfl|tsg|bv|fsv|rc|ogc|stade|olympique|football|futbol)\\b", " ", x)
  trimws(gsub("\\s+", " ", x))
}

# Tria, entre els partits de l'API d'aquell dia, el que correspon a un partit de football-data.org
emparellar_partit <- function(p, llista) {
  if (nrow(llista) == 0) return(NA)
  c1 <- llista[!is.na(llista$gols_local) & llista$gols_local == p$gols_local & llista$gols_visitant == p$gols_visitant, ]
  if (nrow(c1) == 1) return(c1$id_api)
  cand <- if (nrow(c1) > 1) c1 else llista
  dist <- adist(nom_simple(p$local), nom_simple(cand$local))[1, ] / pmax(nchar(nom_simple(p$local)), 1) +
    adist(nom_simple(p$visitant), nom_simple(cand$visitant))[1, ] / pmax(nchar(nom_simple(p$visitant)), 1)
  if (min(dist) > 1.2) return(NA)     # cap s'hi assembla prou
  cand$id_api[which.min(dist)]
}

# ---------- Completa els còrners que falten amb l'API ----------
# falten: partits acabats de football-data.org sense còrners (id, data, local, visitant, gols_local, gols_visitant)
completar_corners_api <- function(codi, falten) {
  if (!api_corners_activa() || nrow(falten) == 0 || is.null(lligues_highlightly[[codi]])) return(invisible())
  ara <- Sys.time()
  c_l <- hl$cache[hl$cache$lliga == codi, ]
  i <- match(falten$id, c_l$id)
  ja <- !is.na(i) & (!is.na(c_l$corners_local[i]) | c_l$intents[i] >= 3 |
                       difftime(ara, as.POSIXct(c_l$ultim_intent[i], tz = "UTC"), units = "hours") < 20)
  falten <- falten[!ja, ]
  if (nrow(falten) == 0) return(invisible())
  falten <- falten[order(falten$data, decreasing = TRUE), ]
  
  tryCatch({
    id_l <- id_lliga_api(codi)
    if (is.na(id_l)) return(invisible())
    falten$dia_utc <- as.Date(format(falten$data, tz = "UTC"))
    for (dia in unique(format(falten$dia_utc))) {
      llista <- llistar_partits_api(id_l, as.Date(dia))
      for (k in which(format(falten$dia_utc) == dia)) {
        p <- falten[k, ]
        id_api <- emparellar_partit(p, llista)
        cr <- c(NA, NA)
        if (!is.na(id_api)) {
          f <- llista[llista$id_api == id_api, ][1, ]
          cr <- corners_partit_api(id_api, f$id_local, f$id_visitant)
        }
        j <- which(hl$cache$lliga == codi & hl$cache$id == p$id)
        intents <- if (length(j)) hl$cache$intents[j] + 1L else 1L
        fila <- data.frame(lliga = codi, id = p$id, id_api = id_api, corners_local = cr[1], corners_visitant = cr[2],
                           intents = intents, ultim_intent = format(ara, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
        if (length(j)) hl$cache[j, ] <- fila else hl$cache <- rbind(hl$cache, fila)
      }
    }
  }, error = function(e) message("Còrners per API (", codi, "): ", conditionMessage(e)))
  invisible()
}

corners_api_lliga <- function(codi) {
  c_l <- hl$cache[hl$cache$lliga == codi & !is.na(hl$cache$corners_local) & !is.na(hl$cache$corners_visitant), ]
  c_l[, c("id", "corners_local", "corners_visitant")]
}