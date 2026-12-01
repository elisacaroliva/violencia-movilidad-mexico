# 11_municipal_sesnsp.R — diseño municipal con el SESNSP 2011-2017: conteos
#                         contra tasas
#
# Propósito
#   Medir la violencia municipal por conteos de homicidio confunde violencia
#   con tamaño de ciudad: los municipios con más homicidios son los más
#   grandes y urbanos. Este script estima el diseño municipal con ambas
#   medidas, lado a lado, para mostrarlo:
#     (1) conteo de homicidios dentro de la entidad
#     (2) tasa por 100 000 dentro de la entidad
#     (3) tasa, controlando tamaño de localidad x rango
#     (4) tasa, con errores agrupados por entidad en lugar de municipio
#   y el estudio de eventos municipal con y sin controles de tamaño.
#   Errores agrupados por municipio de origen salvo en (4).
#   Es material de consulta: la versión final del artículo usa el diseño
#   municipal con homicidios del INEGI (script 14).
# Salida: output/resultados/municipal.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("11. DISEÑO MUNICIPAL CON EL SESNSP 2011-2017")
exigir_poblacion_municipal()

# Datos y medidas ----
# Indicadoras de tamaño de localidad a los 14 años (TAMS), que se usan como
# control en interacción con el rango. Medida por conteos: log(1 + homicidios
# 2011-2017), estandarizada y como desviación de la media de la entidad (Dc).
Mm <- leer_limpio("muestra_municipal")
tdum <- dummies(Mm$tam, "t_")
for (cc in colnames(tdum)) Mm[[cc]] <- tdum[, cc]
TAMS <- colnames(tdum)

Mm$Im_conteo <- zscore(Mm$Im_conteo)
Mm$Dc <- Mm$Im_conteo - ave(Mm$Im_conteo, Mm$p19)
Mm$dosis_c <- Mm$Dc * Mm$frac

# Correlación de cada medida con el origen rural, en niveles y dentro de la
# entidad: si el conteo se correlaciona con lo urbano mucho más que la tasa,
# el conteo mide tamaño de ciudad además de violencia.
R <- list()
corr_c_niv <- cor(Mm$Im_conteo, Mm$rural); corr_r_niv <- cor(Mm$Im, Mm$rural)
corr_c <- cor(Mm$Dc, Mm$rural); corr_r <- cor(Mm$Dm, Mm$rural)
registrar(sprintf("  Correlación con ruralidad, niveles: conteo %+.3f  tasa %+.3f", corr_c_niv, corr_r_niv))
registrar(sprintf("  Correlación con ruralidad, intraestatal: conteo %+.3f  tasa %+.3f", corr_c, corr_r))

# Especificaciones (1) a (4) ----
# estimar_mun(): triple diferencia con la dosis 'termino'. La escala es la
# d.e. de la medida intraestatal que corresponde a la dosis (Dm para la tasa,
# Dc para el conteo), salvo que se indique otra en 'esc'.
estimar_mun <- function(d, termino, controles = NULL, cl = "mun", etiq = "", esc = NULL) {
  trat <- d[[termino]]
  X <- cbind(const = 1, r_ori = d$r_ori, trat = trat, b3 = d$r_ori * trat, bloque_fijos(d, tams = controles))
  m <- mco_agrupado(d$r_des, X, d$factor, d[[cl]])
  k <- if (!is.null(esc)) esc else sd(d[[sub("dosis_c", "Dc", sub("dosis_m", "Dm", termino))]])
  b <- m$coef[["b3"]] * k; se <- m$se[["b3"]] * k
  pend <- pendiente(d$r_ori, d$r_des, d$factor)
  registrar(sprintf("  %-54s b3=%+.4f (%.4f)  t=%+.2f  EMD %3.0f%%", etiq, b, se, b / se, 100 * 2.8 * se / pend))
  list(b = b, se = se, emd_pct = 2.8 * se / pend)
}
t7 <- list()
a <- estimar_mun(Mm, "dosis_c", etiq = "(1) Within-state dose from counts", esc = sd(Mm$Dc))
t7[[1]] <- list(nombre = "(1) Within-state dose from counts", b3 = a$b, se = a$se, t = a$b / a$se, n = nrow(Mm))
a <- estimar_mun(Mm, "dosis_m", etiq = "(2) Within-state dose from rate per 100,000")
t7[[2]] <- list(nombre = "(2) Within-state dose from rate", b3 = a$b, se = a$se, t = a$b / a$se, n = nrow(Mm), emd_pct = a$emd_pct)
a <- estimar_mun(Mm, "dosis_m", controles = TAMS, etiq = "(3) Rate, controlling locality size x rank")
t7[[3]] <- list(nombre = "(3) Rate + locality size x rank", b3 = a$b, se = a$se, t = a$b / a$se, n = nrow(Mm))
a <- estimar_mun(Mm, "dosis_m", cl = "p19", etiq = "(4) Rate, standard errors clustered by state")
t7[[4]] <- list(nombre = "(4) Rate, clustered by state", b3 = a$b, se = a$se, t = a$b / a$se, n = nrow(Mm))
guardar_tabla(filas_a_df(t7), "t7_municipal")

# Perfil por percentil de origen ----
# Perfil por percentil de origen con la especificación (3): efecto de la
# dosis sobre el rango esperado de quien nace en el percentil p, b2 + p b3,
# en puntos de rango por d.e. de la medida intraestatal. Es el renglón
# comparable con Sharkey y Torrats-Espinosa (2017), que también comparan
# condados dentro de un estado.
X3 <- cbind(const = 1, r_ori = Mm$r_ori, trat = Mm$dosis_m, b3 = Mm$r_ori * Mm$dosis_m, bloque_fijos(Mm, tams = TAMS))
m3 <- mco_agrupado(Mm$r_des, X3, Mm$factor, Mm$mun); k3 <- sd(Mm$Dm)
perfil <- lapply(c(0.10, 0.25, 0.50, 0.75, 0.90), function(p) {
  cl <- comb_lineal(m3, c(trat = 1, b3 = p)); b <- cl$est * k3 * 100; se <- cl$se * k3 * 100
  list(percentil = p, efecto = b, se = se, t = b / se, ic_bajo = b - 1.96 * se, ic_alto = b + 1.96 * se, emd = 2.8 * se)
})
registrar("  Perfil por percentil (especificación 3): ",
          paste(sprintf("p%d %+.2f (%.2f)", round(100 * sapply(perfil, `[[`, "percentil")), sapply(perfil, `[[`, "efecto"),
                        sapply(perfil, `[[`, "se")), collapse = "  "))
p25m <- perfil[[2]]
registrar(sprintf("  El intervalo en p25 %s el %.2f de Sharkey y Torrats-Espinosa", 
                  if (p25m$ic_bajo < SHARKEY && SHARKEY < p25m$ic_alto) "contiene" else "excluye", SHARKEY))

# Estudio de eventos municipal, sin y con controles de tamaño de localidad.
ev_sin <- estudio_eventos(Mm, intens_col = "Dm", cl = "mun", escala_k = sd(Mm$Dm))
ev_con <- estudio_eventos(Mm, intens_col = "Dm", cl = "mun", tams = TAMS, escala_k = sd(Mm$Dm))
registrar(sprintf("  Tendencias previas municipales: sin tamaño p = %.3f; con tamaño p = %.3f", ev_sin$p, ev_con$p))

# Resultados y comprobaciones ----
R$municipal <- list(n = nrow(Mm), municipios = length(unique(Mm$mun)),
                    corr_conteo_rural = corr_c, corr_tasa_rural = corr_r,
                    corr_conteo_rural_nivel = corr_c_niv, corr_tasa_rural_nivel = corr_r_niv,
                    de_total = sd(Mm$Im), de_intra = sd(Mm$Dm), especificaciones = t7,
                    p_evento = ev_sin$p, p_evento_sin_controles = ev_sin$p, p_evento_con_controles = ev_con$p,
                    pendiente_base = pendiente(Mm$r_ori, Mm$r_des, Mm$factor),
                    evento = ev_sin$coef, perfil_percentil = perfil,
                    perfil_meta = list(de_intraestatal = k3, contiene_sharkey_p25 = p25m$ic_bajo < SHARKEY && SHARKEY < p25m$ic_alto))
comprobar("Las medidas intraestatales (tasa y conteo) tienen media cero dentro de cada entidad",
          max(abs(tapply(Mm$Dm, Mm$p19, mean))) < 1e-8 && max(abs(tapply(Mm$Dc, Mm$p19, mean))) < 1e-8)
comprobar("Dosis municipal cero para quienes cumplieron 18 antes de 2007", all(Mm$dosis_m[Mm$nac < 1989] == 0))
diagnostico("Varianza de la dosis municipal que no absorben los efectos fijos",
            sprintf("(%.1f%%)", 100 * varianza_residual(Mm$dosis_m, cbind(1, Mm$r_ori, bloque_fijos(Mm, tams = TAMS)), Mm$factor)))
guardar_resultado("municipal", R)
escribir_log("11_municipal_sesnsp")
