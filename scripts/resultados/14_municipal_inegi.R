# 14_municipal_inegi.R — diseño principal: municipios comparados dentro de su
#                        entidad, con defunciones por homicidio del INEGI
#
# Propósito
#   Es la estimación principal del artículo. Atiende las dos debilidades del
#   diseño estatal: más unidades tratadas (821 municipios) y un periodo de
#   comparación anterior al repunte.
#
# Medidas de violencia municipal (todas como desviación de la media de la
# entidad, para comparar municipios del mismo estado)
#   * nivel: log(1 + tasa de homicidio 2007-2017)
#   * aumento (principal): nivel menos log(1 + tasa 1990-2006). Separa al
#     municipio que se volvió violento del que siempre lo fue.
#   * las mismas con homicidios de hombres de 15 a 39 años
#   * SESNSP 2011-2017, como comparación
# Especificación: la del diseño estatal más tamaño de localidad x rango;
# errores agrupados por municipio de origen.
#
# Pruebas
#   * tendencias previas por grupo de nacimiento
#   * placebo: violencia 1990-2006 asignada a quienes tuvieron su ventana
#     formativa en 1990-2006 (no debería tener efecto si el diseño es válido)
#   * control por exposición previa y submuestra sin municipios sin homicidios
#   * submuestra sin corresidentes con sus padres
#   * migración entre municipios: si la violencia expulsó gente y si el
#     resultado cambia entre quienes se quedaron, con prueba formal de la
#     diferencia en un modelo completamente interactuado
#   * perfil del efecto por percentil de origen
#
# Correspondencia con el artículo: cuadro 2; cuadro 3, renglones 1, 6 y 12;
# figura 2, panel b; figura 3 (series municipales).
# Salida: output/resultados/municipal_inegi.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("14. DISEÑO MUNICIPAL CON DEFUNCIONES DEL INEGI (diseño principal)")
exigir_poblacion_municipal()

# Datos y medidas ----
# frac_pre: fracción de la ventana de 10 a 18 años que cayó en 1990-2006 (la
# usa el placebo). intraestatal() estandariza cada medida en la muestra y le
# resta la media de la entidad de origen. cero_pre marca municipios sin
# homicidios en 1990-2006.
M <- leer_limpio("muestra_municipal")
inegi <- leer_limpio("inegi_municipal")
tdum <- dummies(M$tam, "t_"); for (cc in colnames(tdum)) M[[cc]] <- tdum[, cc]; TAMS <- colnames(tdum)
M$frac_pre <- fraccion_ventana(M$nac, 10, 18, PERIODO_PRE[1], PERIODO_PRE[2])
PEND <- pendiente(M$r_ori, M$r_des, M$factor)

M$D_ses <- M$Dm
post <- inegi$post[match(M$mun, inegi$cvemun)]; pre <- inegi$pre[match(M$mun, inegi$cvemun)]
M$D_niv <- intraestatal(log1p(post), M$p19)
M$D_pre <- intraestatal(log1p(pre), M$p19)
M$D_aum <- intraestatal(log1p(post) - log1p(pre), M$p19)
hay_h <- all(c("pre_h", "post_h") %in% names(inegi))
if (hay_h) {
  post_h <- inegi$post_h[match(M$mun, inegi$cvemun)]; pre_h <- inegi$pre_h[match(M$mun, inegi$cvemun)]
  M$D_niv_h <- intraestatal(log1p(post_h), M$p19)
  M$D_aum_h <- intraestatal(log1p(post_h) - log1p(pre_h), M$p19)
}
M$cero_pre <- as.integer(pre == 0)
faltan <- sum(is.na(M$D_niv))
M <- M[!is.na(M$D_niv) & !is.na(M$D_aum), ]
registrar(sprintf("  %s encuestados en %d municipios (%d sin tasa del INEGI)",
                  format(nrow(M), big.mark = ","), length(unique(M$mun)), faltan))
registrar(sprintf("  Pendiente base %.3f; con ventana en 1990-2006: %.1f%%; municipio sin homicidios previos: %.1f%%",
                  PEND, 100 * mean(M$frac_pre > 0), 100 * mean(M$cero_pre)))

# Funciones de estimación ----
# ajustar(): triple diferencia con la medida D por la fracción de la ventana
# 'frac'. Devuelve b3 y el efecto en p25 por d.e. de la medida, el intervalo
# de 95 % del efecto en p25 y si ese intervalo contiene el referente de EE. UU.
# limpio() quita el objeto del modelo antes de guardar; renglon() imprime una
# línea del log.
ajustar <- function(d, D, frac = "frac", extra = NULL, cl = "mun") {
  dosis <- d[[D]] * d[[frac]]
  X <- cbind(const = 1, r_ori = d$r_ori, trat = dosis, b3 = d$r_ori * dosis, bloque_fijos(d, tams = TAMS), extra)
  m <- mco_agrupado(d$r_des, X, d$factor, d[[cl]])
  k <- sd(d[[D]])
  cl25 <- comb_lineal(m, c(trat = 1, b3 = 0.25))
  p25 <- cl25$est * k * 100; se25 <- cl25$se * k * 100
  b <- m$coef[["b3"]] * k; se <- m$se[["b3"]] * k
  list(b3 = b, se = se, t = b / se, emd_pct = 2.8 * se / PEND, p25 = p25, se_p25 = se25,
       ic_bajo = p25 - 1.96 * se25, ic_alto = p25 + 1.96 * se25,
       contiene_sharkey = (p25 - 1.96 * se25 < SHARKEY) && (SHARKEY < p25 + 1.96 * se25),
       n = nrow(d), municipios = length(unique(d$mun)), de = k, modelo = m)
}
limpio <- function(r) { r$modelo <- NULL; r }
renglon <- function(etq, r) registrar(sprintf("  %-46s %+.4f (%.4f) EMD %4.1f%% | p25 %+5.2f (%.2f) [%+5.2f,%+5.2f]%s",
  etq, r$b3, r$se, 100 * r$emd_pct, r$p25, r$se_p25, r$ic_bajo, r$ic_alto,
  if (!is.null(r[["F"]])) sprintf("  F=%.2f p=%.3f", r[["F"]], r[["p"]]) else ""))

# Comprobaciones y equilibrio ----
# Equilibrio: la dosis municipal no debería predecir características fijadas
# antes de la exposición, con efectos fijos de entidad y de año de nacimiento.
FE_mun <- cbind(1, M$r_ori, bloque_fijos(M, tams = TAMS))
comprobar("Todas las medidas municipales tienen media cero dentro de cada entidad",
          all(sapply(c("D_niv", "D_aum", "D_pre"), function(v) max(abs(tapply(M[[v]], M$p19, mean))) < 0.05)))
diagnostico("Varianza del tratamiento principal (aumento) que no absorben los efectos fijos",
            sprintf("(%.1f%%)", 100 * varianza_residual(M$D_aum * M$frac, FE_mun, M$factor)))
diagnostico("Conglomerados del diseño municipal", sprintf("(%d municipios; encuestados por municipio: mediana %d, máximo %d)",
            length(unique(M$mun)), as.integer(median(table(M$mun))), max(table(M$mun))))
for (z in list(c("ed_pad", "Escolaridad de los padres"), c("rural", "Origen rural"))) {
  d <- M[!is.na(M[[z[1]]]), ]
  mb <- mco_agrupado(as.numeric(d[[z[1]]]), cbind(const = 1, dosis = d$D_aum * d$frac, dummies(as.integer(d$p19), "e_"),
                                                   dummies(as.integer(d$nac), "c_")), d$factor, d$mun)
  diagnostico(paste0("Equilibrio del aumento municipal: ", z[2]),
              sprintf("(coeficiente por d.e. %+.3f, ee %.3f, p = %.3f)", mb$coef[["dosis"]] * sd(d$D_aum), mb$se[["dosis"]] * sd(d$D_aum),
                      pval_normal(mb$coef[["dosis"]], mb$se[["dosis"]])))
}

# C. El diseño intraestatal con cada medida ----
# Para cada medida: estimación, estudio de eventos (tendencias previas) y el
# error estándar agrupado por entidad como alternativa.
titulo("C. EL DISEÑO INTRAESTATAL CON CADA MEDIDA")
ESPEC <- list(c("ses", "(1) SESNSP, tasa 2011-17", "D_ses"), c("niv", "(2) INEGI, nivel 2007-17", "D_niv"),
              c("aum", "(3) INEGI, aumento sobre 1990-2006", "D_aum"))
if (hay_h) ESPEC <- c(ESPEC, list(c("niv_h", "(4) INEGI hombres 15-39, nivel", "D_niv_h"),
                                  c("aum_h", "(5) INEGI hombres 15-39, aumento", "D_aum_h")))
EST <- list()
for (e in ESPEC) {
  r <- ajustar(M, e[3])
  ev <- estudio_eventos(M, intens_col = e[3], cl = "mun", tams = TAMS, escala_k = sd(M[[e[3]]]))
  r$F <- ev$F; r$p <- ev$p; r$evento <- ev$coef; r$etiq <- e[2]
  r$se_por_entidad <- ajustar(M, e[3], cl = "p19")$se
  EST[[e[1]]] <- limpio(r); renglon(e[2], r)
}

# D. Violencia previa al repunte ----
# Placebo: la violencia de 1990-2006 asignada a la ventana formativa en
# 1990-2006. Después, el nivel y el aumento controlando por esa exposición
# previa (dpre y su interacción con el rango).
comprobar("El placebo usa solo cohortes con ventana formativa en 1990-2006", all(M$frac_pre[M$nac > 1996] == 0))
titulo("D. VIOLENCIA PREVIA AL REPUNTE")
EST$placebo_pre <- limpio(ajustar(M, "D_pre", frac = "frac_pre"))
EST$placebo_pre$etiq <- "Placebo: violencia 1990-2006 x ventana en 1990-2006"
renglon(EST$placebo_pre$etiq, EST$placebo_pre)
dpre <- M$D_pre * M$frac_pre
ctrl <- cbind(dpre = dpre, dpre_r = dpre * M$r_ori)
EST$niv_ctrl <- limpio(ajustar(M, "D_niv", extra = ctrl)); renglon("Nivel + control de exposición previa", EST$niv_ctrl)
EST$aum_ctrl <- limpio(ajustar(M, "D_aum", extra = ctrl)); renglon("Aumento + control de exposición previa", EST$aum_ctrl)

# E. Sensibilidad ----
# Sin los municipios que no registraron homicidios en 1990-2006 (para ellos
# el aumento coincide con el nivel, porque log(1 + 0) = 0) y sin
# corresidentes con sus padres.
titulo("E. SENSIBILIDAD")
sub <- M[M$cero_pre == 0, ]
for (e in list(c("aum_sin_ceros", "D_aum"), c("niv_sin_ceros", "D_niv"))) {
  r <- ajustar(sub, e[2]); ev <- estudio_eventos(sub, intens_col = e[2], cl = "mun", tams = TAMS, escala_k = sd(sub[[e[2]]]))
  r$F <- ev$F; r$p <- ev$p; EST[[e[1]]] <- limpio(r); renglon(e[1], r)
}
EST$aum_sin_corresidentes <- limpio(ajustar(M[M$corresid == 0, ], "D_aum"))
renglon("Aumento, sin corresidentes", EST$aum_sin_corresidentes)

# F. Migración entre municipios ----
# Requiere la llave del municipio de residencia actual (ESRU_mun_2.dta).
# Primero, si la dosis predice mudarse de municipio (modelo lineal de
# probabilidad); después, el diseño por separado para quienes se quedaron y
# quienes se mudaron.
titulo("F. MIGRACIÓN ENTRE MUNICIPIOS")
mig <- list()
if (file.exists(ARCHIVOS$llave_mun)) {
  k_ <- as.data.frame(haven::zap_labels(haven::read_dta(ARCHIVOS$llave_mun)))
  M$mun_res <- suppressWarnings(as.numeric(k_$municipio[match(M$index, k_$index)]))
  M$movio <- as.integer(is.na(M$mun_res) | M$mun != M$mun_res)
  mig$share_movio <- sum(M$movio * M$factor) / sum(M$factor)
  registrar(sprintf("  Vive hoy en otro municipio que a los 14: %.1f%%", 100 * mig$share_movio))
  for (e in list(c("niv", "D_niv"), c("aum", "D_aum"))) {
    X <- cbind(const = 1, D = M[[e[2]]], dosis = M[[e[2]]] * M$frac, r_ori = M$r_ori,
               dummies(as.integer(M$nac), "c_"), dummies(as.integer(M$p19), "e_"))
    m <- mco_agrupado(M$movio, X, M$factor, M$mun)
    s <- sd(M[[e[2]]]); b <- m$coef[["dosis"]] * s; se <- m$se[["dosis"]] * s
    mig[[paste0("salida_", e[1])]] <- list(b = b, se = se, cota_sup = b + 1.96 * se)
    registrar(sprintf("  Salida sobre la dosis (%s): %+.4f (%.4f); cota superior %.1f pp", e[2], b, se, 100 * (b + 1.96 * se)))
  }
  for (g in list(c("quedo", 0), c("movio", 1))) for (e in list(c("niv", "D_niv"), c("aum", "D_aum"))) {
    d <- M[M$movio == as.integer(g[2]), ]
    r <- limpio(ajustar(d, e[2])); r$etiq <- paste(g[1], e[2]); mig[[paste0(g[1], "_", e[1])]] <- r
    renglon(r$etiq, r)
  }
  # Prueba formal de la diferencia entre quienes se quedaron y quienes se
  # mudaron. Las dos estimaciones anteriores salen de muestras separadas y
  # cada una estandariza la medida dentro de su submuestra, así que no se
  # pueden comparar directamente. Aquí se estima un solo modelo con todas las
  # variables interactuadas con la indicadora de mudanza (equivale a las dos
  # regresiones por separado), se expresa todo por d.e. de la muestra
  # completa y se agrupa por municipio de origen, de modo que la covarianza
  # entre los dos grupos del mismo municipio entra en el error de la
  # diferencia. Mudarse puede ser consecuencia de la violencia, así que
  # la comparación es descriptiva.
  titulo("F2. ¿DIFIERE EL EFECTO ENTRE QUIENES SE QUEDARON Y QUIENES SE MUDARON?")
  for (e in list(c("niv", "D_niv"), c("aum", "D_aum"))) {
    dosis <- M[[e[2]]] * M$frac
    Xb <- cbind(const = 1, r_ori = M$r_ori, trat = dosis, b3 = M$r_ori * dosis, bloque_fijos(M, tams = TAMS))
    Xm <- Xb * M$movio; colnames(Xm) <- paste0("m_", colnames(Xb))
    m <- mco_agrupado(M$r_des, cbind(Xb, Xm), M$factor, M$mun)
    k <- sd(M[[e[2]]])
    comprobar(paste0("La diferencia quedarse-mudarse está identificada (", e[2], ")"),
              sin_alias(m, c("trat", "b3", "m_trat", "m_b3")))
    g_q <- list(b3 = comb_lineal(m, c(b3 = 1)), p25 = comb_lineal(m, c(trat = 1, b3 = 0.25)))
    g_m <- list(b3 = comb_lineal(m, c(b3 = 1, m_b3 = 1)),
                p25 = comb_lineal(m, c(trat = 1, b3 = 0.25, m_trat = 1, m_b3 = 0.25)))
    d_b3 <- comb_lineal(m, c(m_b3 = 1)); d_p25 <- comb_lineal(m, c(m_trat = 1, m_b3 = 0.25))
    conj <- prueba_F(m, c("m_trat", "m_b3"))
    esc <- function(cl, f) list(est = cl$est * k * f, se = cl$se * k * f, p = cl$p)
    mig[[paste0("diferencia_", e[1])]] <- list(
      de_comun = k,
      quedo = list(b3 = esc(g_q$b3, 1), p25 = esc(g_q$p25, 100)),
      movio = list(b3 = esc(g_m$b3, 1), p25 = esc(g_m$p25, 100)),
      dif_b3 = esc(d_b3, 1), dif_p25 = esc(d_p25, 100),
      F_conjunta = conj$F, p_conjunta = conj$p)
    x <- mig[[paste0("diferencia_", e[1])]]
    registrar(sprintf("  %s (d.e. común %.3f): quedaron p25 %+.2f (%.2f); se mudaron p25 %+.2f (%.2f)",
                      e[2], k, x$quedo$p25$est, x$quedo$p25$se, x$movio$p25$est, x$movio$p25$se))
    registrar(sprintf("    diferencia en b3 %+.4f (%.4f), p = %.3f; en p25 %+.2f (%.2f), p = %.3f; conjunta F = %.2f, p = %.3f",
                      x$dif_b3$est, x$dif_b3$se, x$dif_b3$p, x$dif_p25$est, x$dif_p25$se, x$dif_p25$p,
                      x$F_conjunta, x$p_conjunta))
  }
} else registrar("  Sin la llave de municipio de residencia (ESRU_mun_2.dta); se omite.")

# G. Perfil por percentil de origen ----
# Efecto sobre el rango esperado de quien nace en el percentil p (b2 + p b3),
# en puntos de rango por d.e., para el aumento y el nivel (figura 3).
titulo("G. PERFIL POR PERCENTIL DE ORIGEN")
perfil <- list()
for (D in c("D_aum", "D_niv")) {
  r <- ajustar(M, D)
  perfil[[D]] <- lapply(c(0.10, 0.25, 0.50, 0.75, 0.90), function(p) {
    cl <- comb_lineal(r$modelo, c(trat = 1, b3 = p)); e <- cl$est * r$de * 100; s <- cl$se * r$de * 100
    list(percentil = p, efecto = e, se = s, ic_bajo = e - 1.96 * s, ic_alto = e + 1.96 * s)
  })
  registrar(sprintf("  %s: %s", D, paste(sapply(perfil[[D]], function(f) sprintf("p%d %+.2f (%.2f)",
                     round(100 * f$percentil), f$efecto, f$se)), collapse = "  ")))
}
guardar_tabla(do.call(rbind, lapply(names(perfil), function(D) cbind(medida = D, filas_a_df(perfil[[D]])))), "t_perfil_percentil_municipal")
guardar_tabla(do.call(rbind, lapply(names(EST), function(k) data.frame(clave = k, b3 = EST[[k]]$b3, se = EST[[k]]$se,
  p25 = EST[[k]]$p25, se_p25 = EST[[k]]$se_p25, F = if (is.null(EST[[k]][["F"]])) NA else EST[[k]][["F"]],
  p = if (is.null(EST[[k]][["p"]])) NA else EST[[k]][["p"]], n = EST[[k]]$n))), "tm_municipal_inegi")

# Resultados ----
cc <- function(a, b) cor(M[[a]], M[[b]])
R <- list(municipal_inegi = list(
  periodos = list(pre = PERIODO_PRE, post = PERIODO_POST),
  n = nrow(M), municipios = length(unique(M$mun)), pendiente_base = PEND,
  share_ventana_pre = mean(M$frac_pre > 0), share_cero_pre = mean(M$cero_pre),
  corr = list(`D_ses~D_niv` = cc("D_ses", "D_niv"), `D_niv~D_aum` = cc("D_niv", "D_aum"),
              `D_niv~D_pre` = cc("D_niv", "D_pre"), `D_aum~D_pre` = cc("D_aum", "D_pre")),
  estimaciones = EST, migracion = mig),
  complementos = list(perfil_municipal_inegi = perfil))
guardar_resultado("municipal_inegi", R)
escribir_log("14_municipal_inegi")
