# 15_terciles_y_delitos.R — prueba del mecanismo: qué delito afecta a quién
#
# Propósito
#   El signo del efecto es teóricamente incierto. Si el homicidio daña más a
#   quien viene de abajo, sube la pendiente; si la extorsión y el secuestro
#   dañan más a los hogares de ingreso medio y alto, la bajan. Un índice que
#   mezcla delitos podría cancelar efectos opuestos. Este script lo prueba:
#   A. Efecto de la dosis por tercil del rango de origen, con tres medidas
#      municipales y tres estatales.
#   B. Cada delito del índice municipal del SESNSP por separado, con
#      corrección de Holm por las cuatro pruebas.
#   C. Predicción fijada de antemano: la extorsión daña más a los hijos de
#      padres con negocio propio que a los de asalariados.
#   D. Predicción fijada de antemano: el secuestro daña más al tercil alto.
#   P1, P2 y P3 son las tres pruebas del mecanismo; las predicciones de P2 y
#   P3 se plantean antes de ver los resultados.
#
# Correspondencia con el artículo: cuadro 4, paneles A y B (junto con el
# script 21).
# Salida: output/resultados/terciles_delitos.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("15. PRUEBA DEL MECANISMO: TERCILES Y DELITOS")
exigir_poblacion_municipal()
if (!requireNamespace("sf", quietly = TRUE)) stop("Instala el paquete 'sf'")

# Datos ----
# Mm: muestra municipal; M: muestra estatal; I_est: medidas estatales del
# INEGI (script 13); idx: índice municipal de cuatro delitos (script 05).
Mm <- leer_limpio("muestra_municipal")
inegi <- leer_limpio("inegi_municipal")
M <- leer_limpio("muestra_estatal")
I_est <- leer_limpio("inegi_estatal_indices")
idx <- sf::st_drop_geometry(leer_limpio("mapa_municipios"))   # índice municipal de cuatro delitos
tdum <- dummies(Mm$tam, "t_"); for (cc in colnames(tdum)) Mm[[cc]] <- tdum[, cc]; TAMS <- colnames(tdum)
NOM <- c("Tercil bajo", "Tercil medio", "Tercil alto")
# Tercil del rango de origen: 0 = bajo, 1 = medio, 2 = alto.
tercil <- function(r) pmin(floor(r * 3), 2)

# por_tercil(): en lugar de una pendiente común, la dosis entra interactuada
# con cada tercil (T0, T1, T2), además de las indicadoras de tercil. Cada
# coeficiente es el efecto de la dosis sobre el rango de destino en ese
# tercil, en puntos de rango por d.e.; se reporta también alto menos bajo.
por_tercil <- function(d, dosis, k, cl, controles = NULL) {
  t <- tercil(d$r_ori)
  Tm <- sapply(0:2, function(j) dosis * (t == j)); colnames(Tm) <- paste0("T", 0:2)
  X <- cbind(const = 1, Tm, r_ori = d$r_ori, t1 = as.numeric(t == 1), t2 = as.numeric(t == 2),
             bloque_fijos(d, tams = controles))
  m <- mco_agrupado(d$r_des, X, d$factor, d[[cl]])
  out <- lapply(0:2, function(j) list(tercil = NOM[j + 1], efecto = m$coef[[paste0("T", j)]] * k * 100,
                                      se = m$se[[paste0("T", j)]] * k * 100))
  cl2 <- comb_lineal(m, c(T2 = 1, T0 = -1))
  list(terciles = out, alto_menos_bajo = list(efecto = cl2$est * k * 100, se = cl2$se * k * 100, p = cl2$p))
}
mostrar <- function(etq, r) registrar(sprintf("  %-38s %s   alto-bajo %+5.2f (%.2f) p=%.3f", etq,
  paste(sapply(r$terciles, function(x) sprintf("%+5.2f (%.2f)", x$efecto, x$se)), collapse = "  "),
  r$alto_menos_bajo$efecto, r$alto_menos_bajo$se, r$alto_menos_bajo$p))

# A. Efecto por tercil de origen ----
titulo("A. EFECTO POR TERCIL DE ORIGEN")
post <- inegi$post[match(Mm$mun, inegi$cvemun)]; pre <- inegi$pre[match(Mm$mun, inegi$cvemun)]
TER <- list()
for (e in list(list("mun_aumento", "Municipal, aumento sobre 1990-2006", intraestatal(log1p(post) - log1p(pre), Mm$p19)),
               list("mun_nivel", "Municipal, nivel 2007-17", intraestatal(log1p(post), Mm$p19)),
               list("mun_sesnsp", "Municipal, SESNSP 2011-17", Mm$Dm))) {
  ok <- !is.na(e[[3]])
  r <- por_tercil(Mm[ok, ], e[[3]][ok] * Mm$frac[ok], sd(e[[3]][ok]), "mun", TAMS)
  r$etiq <- e[[2]]; TER[[e[[1]]]] <- r; mostrar(e[[2]], r)
}
K <- sd(tapply(M$intens, M$p19, function(x) x[1]))
r <- por_tercil(M, M$dosis, K, "p19"); r$etiq <- "Estatal, SESNSP cuatro delitos"; TER$est_sesnsp <- r; mostrar(r$etiq, r)
for (e in list(c("est_inegi_nivel", "Estatal, INEGI nivel 2007-17", "INEGI nivel 2007-17"),
               c("est_inegi_aumento", "Estatal, INEGI aumento sobre 1990-97", "INEGI aumento vs 1990-97"))) {
  I <- as.numeric(I_est[[e[3]]][as.character(M$p19)])
  r <- por_tercil(M, I * M$frac, 1, "p19"); r$etiq <- e[2]; TER[[e[1]]] <- r; mostrar(e[2], r)
}

# Delitos separados: datos ----
# D2: muestra municipal con índice de cuatro delitos. padre: trabajo del
# principal sostén del hogar a los 14 años (p49): negocio propio (4, 5, 6),
# asalariado (1, 2), jornalero (3) u otro. D_<delito>: medida intraestatal de
# cada delito.
DEL <- c(homicidio = "Homicidio doloso", extorsion = "Extorsión", secuestro = "Secuestro",
         robo_carr = "Robo en carreteras con violencia")
D2 <- Mm[Mm$mun %in% idx$cvemun, ]
p49 <- suppressWarnings(as.numeric(D2$p49))
D2$padre <- ifelse(p49 %in% c(4, 5, 6), "negocio", ifelse(p49 %in% c(1, 2), "asalariado",
                   ifelse(!is.na(p49) & p49 == 3, "jornalero", "otro")))
D2$tercil <- tercil(D2$r_ori)
for (k in names(DEL)) D2[[paste0("D_", k)]] <- intraestatal(idx[[paste0(k, "_z")]][match(D2$mun, idx$cvemun)], D2$p19)

# ajustar_del(): triple diferencia con un delito; devuelve efectos en p25 y
# p50, b3, valores p y, si se pide, la prueba de tendencias previas.
# quitar_constantes = TRUE porque en submuestras chicas algún año de
# nacimiento puede no aparecer.
ajustar_del <- function(d, D, previas = TRUE) {
  dos <- d[[D]] * d$frac
  X <- cbind(const = 1, r_ori = d$r_ori, trat = dos, b3 = d$r_ori * dos, bloque_fijos(d, tams = TAMS))
  m <- mco_agrupado(d$r_des, X, d$factor, d$mun, quitar_constantes = TRUE)
  k <- sd(d[[D]]); out <- list()
  for (p in c(0.25, 0.50)) {
    cl <- comb_lineal(m, c(trat = 1, b3 = p))
    out[[paste0("p", 100 * p)]] <- cl$est * k * 100; out[[paste0("se_p", 100 * p)]] <- cl$se * k * 100
  }
  out$b3 <- m$coef[["b3"]] * k; out$se <- m$se[["b3"]] * k; out$n <- nrow(d); out$municipios <- length(unique(d$mun))
  out$p_p25 <- pval_normal(out$p25, out$se_p25); out$p_b3 <- pval_normal(out$b3, out$se)
  out$contiene_sharkey <- (out$p25 - 1.96 * out$se_p25 < SHARKEY) && (SHARKEY < out$p25 + 1.96 * out$se_p25)
  if (previas) {
    ev <- estudio_eventos(d, intens_col = D, cl = "mun", tams = TAMS, escala_k = k)
    out$F <- ev$F; out$p_previas <- ev$p
  }
  out
}

# B. P1: cada delito por separado ----
titulo("B. P1 — CADA DELITO POR SEPARADO EN EL DISEÑO MUNICIPAL")
P1 <- lapply(names(DEL), function(k) { r <- ajustar_del(D2, paste0("D_", k)); r$delito <- DEL[[k]]; r })
names(P1) <- names(DEL)
hp <- holm(sapply(P1, `[[`, "p_p25")); hb <- holm(sapply(P1, `[[`, "p_b3"))
for (i in seq_along(P1)) {
  P1[[i]]$p_p25_holm <- hp[i]; P1[[i]]$p_b3_holm <- hb[i]
  x <- P1[[i]]
  registrar(sprintf("  %-34s b3 %+.4f (%.4f)  p25 %+5.2f (%.2f) p Holm %.3f  previas p %.3f",
                    x$delito, x$b3, x$se, x$p25, x$se_p25, x$p_p25_holm, x$p_previas))
}
comprobar("Holm: los valores p corregidos nunca son menores que los originales ni mayores que 1",
          all(hp >= sapply(P1, `[[`, "p_p25") - 1e-12 & hp <= 1))

# C. P2: extorsión según el trabajo del padre ----
# La diferencia negocio menos asalariado se calcula con las dos estimaciones
# por separado; su error estándar supone independencia entre submuestras.
titulo("C. P2 — EXTORSIÓN SEGÚN EL TRABAJO DEL PADRE")
P2 <- list()
for (g in c("negocio", "asalariado", "jornalero")) {
  P2[[g]] <- ajustar_del(D2[D2$padre == g, ], "D_extorsion", previas = FALSE)
  registrar(sprintf("  %-12s p25 %+5.2f (%.2f)  n %d", g, P2[[g]]$p25, P2[[g]]$se_p25, P2[[g]]$n))
}
for (p in c("p25", "p50")) {
  dif <- P2$negocio[[p]] - P2$asalariado[[p]]
  se <- sqrt(P2$negocio[[paste0("se_", p)]]^2 + P2$asalariado[[paste0("se_", p)]]^2)
  P2[[paste0("dif_", p)]] <- list(dif = dif, se = se, p = pval_normal(dif, se))
}
registrar(sprintf("  Negocio - asalariado en p25: %+.2f (%.2f)", P2$dif_p25$dif, P2$dif_p25$se))

# D. P3: cada delito por tercil de origen ----
titulo("D. P3 — POR TERCIL DE ORIGEN")
P3 <- list()
for (k in c("secuestro", "extorsion", "homicidio")) {
  D <- paste0("D_", k); dos <- D2[[D]] * D2$frac
  Tm <- sapply(0:2, function(j) dos * (D2$tercil == j)); colnames(Tm) <- paste0("T", 0:2)
  X <- cbind(const = 1, Tm, r_ori = D2$r_ori, bloque_fijos(D2, tams = TAMS),
             t1 = as.numeric(D2$tercil == 1), t2 = as.numeric(D2$tercil == 2))
  m <- mco_agrupado(D2$r_des, X, D2$factor, D2$mun)
  kk <- sd(D2[[D]]) * 100
  cl <- comb_lineal(m, c(T2 = 1, T0 = -1))
  P3[[k]] <- list(terciles = lapply(0:2, function(j) list(efecto = m$coef[[paste0("T", j)]] * kk,
                                                          se = m$se[[paste0("T", j)]] * kk)),
                  alto_menos_bajo = cl$est * kk, se_dif = cl$se * kk, p_dif = cl$p)
  registrar(sprintf("  %-10s alto %+5.2f (%.2f)  alto-bajo %+5.2f (%.2f) p=%.3f", k,
                    P3[[k]]$terciles[[3]]$efecto, P3[[k]]$terciles[[3]]$se, cl$est * kk, cl$se * kk, cl$p))
}

# Resultados ----
R <- list(terciles_origen = TER,
          delitos_separados = list(P1_diseno_municipal = P1, P2_extorsion_por_padre = P2,
                                   P3_por_tercil = P3, periodo = c(2011, 2017)))
guardar_resultado("terciles_delitos", R)
escribir_log("15_terciles_y_delitos")
