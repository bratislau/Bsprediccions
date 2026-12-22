# =====================================================================================
# MODEL DE CÒRNERS: QUI EN FARÀ MÉS (BSPrediccions)
# =====================================================================================
# El mateix plantejament que el pronòstic de gols, però amb còrners:
#   1. Forces de còrners de cada equip (a favor i en contra, a casa i a fora) amb estimar_forces(),
#      la mateixa funció del model 1X2 (regularització, ponderació temporal i temporada anterior),
#      passant-li els còrners en lloc dels gols.
#   2. Còrners esperats:  λ_local = mu_L · atac_casa(local) · encaixat_fora(visitant)
#                         λ_visitant = mu_V · atac_fora(visitant) · encaixat_casa(local)
#      (la funció lambdes() del model 1X2).
#   3. Connexió amb el pronòstic de gols (opcional, ajust_escenaris): els equips que van perdent solen
#      fer més còrners. Amb tots els partits de la lliga anteriors al tall es calcula, per a cada
#      resultat s ∈ {1, X, 2}, quants còrners fan locals i visitants respecte als esperats:
#          r_L(s) = (Σ còrners_local_s + K·m_L) / (Σ λ_local_s + K·m_L)       (K = k_escenari partits, m_L = λ mitjana)
#      i es barregen els tres escenaris amb les probabilitats P1, PX, P2 del model de gols:
#          P(còrners local = i, visitant = j) = Σ_s P_s · Poisson(i; λ_L·r_L(s)) · Poisson(j; λ_V·r_V(s))
#      Sense l'ajust: P(i, j) = Poisson(i; λ_L) · Poisson(j; λ_V), igual que els gols.
#   4. Probabilitats: 1 = el local fa més còrners, X = els mateixos, 2 = el visitant en fa més.
#      Total esperat = λ_L + λ_V (amb l'ajust, la mitjana ponderada pels escenaris).
#
# Només es fan servir partits de la mateixa competició i anteriors al tall (cap informació futura).
# Necessita les funcions del model 1X2 (estimar_forces, lambdes, prob_1x2, prior_temporada_anterior).
# =====================================================================================

parametres_corners <- list(
  nom               = "Fuerzas de córners (Poisson)",
  k_lliga           = 8,      # partits "fictícis" cap a la força prèvia (com al 1X2)
  k_condicio        = 30,     # partits "fictícis" de la força general a la de casa / fora
  xi                = 0.002,  # ritme d'oblit per dia (0.002 -> mitja vida de 347 dies)
  pes_anterior      = 1,      # quant es fia de la temporada anterior (0 = gens)
  ajust_escenaris   = TRUE,   # barrejar escenaris amb P1, PX, P2 del pronòstic de gols
  k_escenari        = 30,     # partits "fictícis" que estiren r(s) cap a 1
  lambda_min        = 0.5, lambda_max = 20,
  min_partits_equip = 3       # partits mínims de cada equip a la competició (aquesta temporada)
)
# Valors provisionals: s'han de fixar amb validacio_corners.R.

# Partits amb còrners -> format de estimar_forces() (els "gols" són els còrners)
jugats_corners <- function(cp) {
  cp <- cp[!is.na(cp$corners_local) & !is.na(cp$corners_visitant), ]
  data.frame(id = seq_len(nrow(cp)), data = as.POSIXct(cp$dia, tz = "UTC") + 12 * 3600,
             local = cp$local, visitant = cp$visitant, fase = "REGULAR_SEASON",
             gols_local = cp$corners_local, gols_visitant = cp$corners_visitant,
             res = ifelse(cp$gols_local > cp$gols_visitant, "1", ifelse(cp$gols_local == cp$gols_visitant, "X", "2")),
             stringsAsFactors = FALSE)
}

prior_corners <- function(cp_anterior, equips_actuals, pc = parametres_corners) {
  if (is.null(cp_anterior) || nrow(cp_anterior) == 0 || pc$pes_anterior <= 0) return(NULL)
  prior_temporada_anterior(jugats_corners(cp_anterior), equips_actuals, pc)
}

# ---------- Forces de còrners fins al dia de tall (Date: només partits amb dia < tall) ----------
estadistiques_corners <- function(cp, tall, pc = parametres_corners, prior = NULL, equips = NULL) {
  jug <- jugats_corners(cp[cp$dia < tall, ])
  f <- tryCatch(estimar_forces(jug, as.POSIXct(tall, tz = "UTC"), pc, prior, equips), error = function(e) NULL)
  if (is.null(f)) return(NULL)
  r <- list(L = c("1" = 1, X = 1, "2" = 1), V = c("1" = 1, X = 1, "2" = 1))
  if (isTRUE(pc$ajust_escenaris) && nrow(jug) > 0) {
    l <- lambdes(match(jug$local, f$equips$equip), match(jug$visitant, f$equips$equip), f, pc)
    mL <- mean(l$local); mV <- mean(l$visitant); K <- pc$k_escenari
    for (s in c("1", "X", "2")) {
      i <- jug$res == s
      r$L[s] <- (sum(jug$gols_local[i])    + K * mL) / (sum(l$local[i])    + K * mL)
      r$V[s] <- (sum(jug$gols_visitant[i]) + K * mV) / (sum(l$visitant[i]) + K * mV)
    }
  }
  pj <- table(c(jug$local, jug$visitant))
  list(forces = f, r = r, partits_equip = setNames(as.integer(pj), names(pj)), n_partits = nrow(jug))
}

# ---------- Còrners esperats per escenari (vectoritzat) ----------
# Retorna matrius n × 3 (columnes 1, X, 2) per al local i el visitant.
lambdes_corners <- function(est, local, visitant, pc = parametres_corners) {
  l <- lambdes(match(local, est$forces$equips$equip), match(visitant, est$forces$equips$equip), est$forces, pc)
  list(local    = outer(l$local, est$r$L),
       visitant = outer(l$visitant, est$r$V))
}

# Probabilitats 1X2 de còrners (vectoritzat). P: n × 3 (P1, PX, P2 de gols); LL, LV: n × 3
prob_1x2_corners <- function(P, LL, LV) {
  P <- P / rowSums(P)
  P[, 1] * prob_1x2(LL[, 1], LV[, 1]) + P[, 2] * prob_1x2(LL[, 2], LV[, 2]) + P[, 3] * prob_1x2(LL[, 3], LV[, 3])
}

# ---------- Pronòstic d'un partit ----------
preveure_corners <- function(est, local, visitant, p_gols, pc = parametres_corners) {
  if (is.null(est)) return(NULL)
  pj <- est$partits_equip
  n_l <- if (is.na(pj[local])) 0L else pj[[local]]; n_v <- if (is.na(pj[visitant])) 0L else pj[[visitant]]
  if (n_l < pc$min_partits_equip || n_v < pc$min_partits_equip) return(NULL)
  if (is.na(match(local, est$forces$equips$equip)) || is.na(match(visitant, est$forces$equips$equip))) return(NULL)
  P <- matrix(p_gols / sum(p_gols), nrow = 1)
  l <- lambdes_corners(est, local, visitant, pc)
  p <- prob_1x2_corners(P, l$local, l$visitant)[1, ]
  stopifnot(abs(sum(p) - 1) < 1e-9)
  esp_l <- sum(P * l$local); esp_v <- sum(P * l$visitant)
  noms <- c("Local", "Igualtat", "Visitant")
  list(p = setNames(p, c("1", "X", "2")),
       guanyador = noms[which.max(p)], pronostic = c("1", "X", "2")[which.max(p)],
       esperats_local = esp_l, esperats_visitant = esp_v, esperats_total = esp_l + esp_v,
       partits = c(local = n_l, visitant = n_v))
}
# ==== FI DEL MODEL DE CÒRNERS ====