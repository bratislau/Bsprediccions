# ---------- Enviament de les imatges de la jornada a Telegram ----------
# Es crida des del final d'analisi_resultats.Rmd: enviar_imatges_telegram(resultats, historic)
#
# Variables d'entorn (secrets de GitHub). Si en falta alguna, no s'envia res:
#   TELEGRAM_BOT_TOKEN   el que dona @BotFather
#   TELEGRAM_CHAT_ID     @nom_del_canal (canal públic) o -100xxxxxxxxxx (canal privat)
#
# Quan s'envia cada imatge (una sola vegada per competició i jornada):
#   pronòstics  -> quan falten menys de 'hores_abans' hores per al primer partit de la jornada
#   resultats   -> quan s'han acabat els partits de la jornada anterior (els ajornats no la bloquegen)
# El que ja s'ha enviat s'apunta a telegram_enviats.csv: el workflow n'ha de fer commit.

fitxer_telegram <- "telegram_enviats.csv"
hores_abans     <- 36   # marge ampli perquè un workflow diari no se salti cap jornada
dies_maxims     <- 7    # no s'envien resultats de jornades acabades fa més dies

telegram_configurat <- function()
  Sys.getenv("TELEGRAM_BOT_TOKEN") != "" && Sys.getenv("TELEGRAM_CHAT_ID") != ""

# Envia una imatge. Retorna TRUE si Telegram l'ha acceptada.
enviar_foto_telegram <- function(fitxer, text) {
  resposta <- tryCatch(
    httr::POST(paste0("https://api.telegram.org/bot", Sys.getenv("TELEGRAM_BOT_TOKEN"), "/sendPhoto"),
               body = list(chat_id = Sys.getenv("TELEGRAM_CHAT_ID"), caption = text,
                           photo = httr::upload_file(fitxer, type = "image/png")),
               encode = "multipart", httr::timeout(60)),
    error = function(e) NULL)
  if (is.null(resposta)) { message("Telegram: no s'hi ha pogut connectar"); return(FALSE) }
  if (httr::status_code(resposta) == 200) return(TRUE)
  message("Telegram: error ", httr::status_code(resposta), " - ",
          httr::content(resposta, "text", encoding = "UTF-8"))
  FALSE
}

# Prova manual: provar_telegram("_site/laliga/menu-jornada.png")
provar_telegram <- function(fitxer) {
  if (!telegram_configurat()) stop("Falten TELEGRAM_BOT_TOKEN o TELEGRAM_CHAT_ID")
  enviar_foto_telegram(fitxer, "Prueba")
}

text_telegram <- function(titol, r) paste0(
  titol, "\n",
  if (url_base != "") paste0("\nAnálisis completo: ", url_base, "/", slug_lliga[[r$codi]], "/\n") else "",
  "\nPronósticos estadísticos, no consejos de apuestas. +18 · El juego es un riesgo: juegoseguro.es")

enviar_imatges_telegram <- function(resultats, historic, ara = Sys.time()) {
  if (!telegram_configurat()) { message("Telegram: sense configurar, no s'envia res"); return(invisible()) }
  enviats <- if (file.exists(fitxer_telegram))
    read.csv(fitxer_telegram, colClasses = "character", encoding = "UTF-8") else
    data.frame(clau = character(), enviat = character())

  envia <- function(r, tipus, jornada, fitxer, titol) {
    clau <- paste(r$codi, r$temporada, tipus, jornada, sep = "|")
    if (clau %in% enviats$clau) return(invisible())
    if (!enviar_foto_telegram(fitxer, text_telegram(titol, r))) return(invisible())   # es reintentarà
    enviats <<- rbind(enviats, data.frame(clau = clau, enviat = format(ara, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
    write.csv(enviats, fitxer_telegram, row.names = FALSE, fileEncoding = "UTF-8")
    message("Telegram: enviat ", clau)
    Sys.sleep(3)   # Telegram limita els missatges per minut
  }

  for (r in resultats) {
    if (!is.null(r$error)) next

    # Resultats de la jornada anterior
    if (!is.null(r$imatge_ant) && file.exists(r$imatge_ant)) {
      h <- historic[historic$lliga == r$codi & historic$id %in% r$anterior$ids, ]
      dies <- as.numeric(difftime(ara, as.POSIXct(h$data, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), units = "days"))
      acabat <- !is.na(h$real)
      falten <- any(!acabat & dies < 1 & dies > -4)   # encara se n'han de jugar (o falta el resultat)
      if (any(acabat) && !falten && min(dies[acabat]) <= dies_maxims)
        envia(r, "resultats", r$anterior$titol, r$imatge_ant,
              paste0("✅ ", r$nom, " · Resultados ", tolower(r$anterior$titol)))
    }

    # Pronòstics de la jornada actual (inici = primer partit del nucli, sense comptar els avançats)
    if (!is.null(r$imatge) && file.exists(r$imatge)) {
      inici <- max(talls_jornada(r$jornada$data))
      hores <- as.numeric(difftime(inici, ara, units = "hours"))
      if (hores > 0 && hores <= hores_abans)
        envia(r, "pronostics", r$titol_jornada, r$imatge,
              paste0("⚽ ", r$nom, " · Pronósticos ", tolower(r$titol_jornada)))
    }
  }
  invisible()
}
