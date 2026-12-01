# 13_inegi_estatal.R — diseño estatal con tres definiciones del tratamiento y
#                      comparación entre fuentes de violencia
#
# Propósito
#   La serie del SESNSP empieza en 1997, cuando varias entidades ya eran
#   violentas. Con las actas de defunción del INEGI desde 1990 se pregunta si
#   el resultado estatal cambia al medir la violencia de otra forma:
#     (1) SESNSP, índice de cuatro delitos (el modelo principal estatal)
#     (2) INEGI, nivel: z de log(1 + tasa media de homicidio 2007-2017)
#     (3) INEGI, aumento: z de log(1 + tasa 2007-17) - log(1 + tasa 1990-97)
#   Para cada una: b3, efecto en el percentil 25, tendencias previas y
#   permutación de b3 y del efecto en p25.
#   Además compara las dos fuentes (SESNSP e INEGI) celda por celda.
# Salida: output/resultados/inegi.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("13. DISEÑO ESTATAL: TRES DEFINICIONES DEL TRATAMIENTO")
exigir_poblacion_municipal()

# Medidas del INEGI por entidad ----
E <- leer_limpio("inegi_estatal")                 # homicidios INEGI y población CONAPO por entidad y año
media_periodo <- function(a0, a1) { x <- E[E$anio >= a0 & E$anio <= a1, ]; tapply(x$tasa, x$cve, mean) }
pre <- media_periodo(1990, 1997); post <- media_periodo(2007, 2017)
INDICES <- list(`INEGI nivel 2007-17` = zscore(log1p(post)),
                `INEGI aumento vs 1990-97` = zscore(log1p(post) - log1p(pre)))

saveRDS(INDICES, file.path(RUTAS$clean, "inegi_estatal_indices.rds"))

# Serie nacional y comparación de fuentes ----
# Serie nacional de homicidios del INEGI (suma de homicidios entre suma de población)
nac <- aggregate(cbind(homicidios, pob) ~ anio, data = E, FUN = sum)
serie <- setNames(as.list(nac$homicidios / nac$pob * 1e5), nac$anio)
registrar(sprintf("  Tasa nacional: 1990 %.1f, 2007 %.1f, 2011 %.1f, 2017 %.1f",
                  serie[["1990"]], serie[["2007"]], serie[["2011"]], serie[["2017"]]))
registrar(sprintf("  Promedio de las tasas estatales: 1990-1997 %.1f; 2007-2017 %.1f. Michoacán: %.1f y %.1f",
                  mean(pre), mean(post), pre[["16"]], post[["16"]]))

# Las dos fuentes, celda por celda (entidad x año, 1997-2017): correlación de
# las tasas y brecha relativa. Una brecha que varía mucho entre entidades
# indica error de medición no clásico en el registro de denuncias.
panel <- leer_limpio("panel_sesnsp")
cmp <- merge(E[, c("cve", "anio", "tasa")], data.frame(cve = panel$cve, anio = panel$year, tasa_ses = panel$homicidio_t),
             by = c("cve", "anio"))
cmp <- cmp[complete.cases(cmp), ]
por_ent <- sapply(split(cmp, cmp$cve), function(d) (mean(d$tasa) - mean(d$tasa_ses)) / mean(d$tasa_ses))
comp_ses <- list(celdas = nrow(cmp), correlacion = cor(cmp$tasa, cmp$tasa_ses),
                 brecha_agregada = (sum(cmp$tasa) - sum(cmp$tasa_ses)) / sum(cmp$tasa_ses),
                 brecha_min = min(por_ent), entidad_brecha_min = as.integer(names(por_ent)[which.min(por_ent)]),
                 brecha_max = max(por_ent), entidad_brecha_max = as.integer(names(por_ent)[which.max(por_ent)]))
registrar(sprintf("  INEGI contra SESNSP, %d celdas: correlación %.3f; brecha por entidad de %+.0f%% a %+.0f%%",
                  comp_ses$celdas, comp_ses$correlacion, 100 * comp_ses$brecha_min, 100 * comp_ses$brecha_max))

# Estimaciones con cada definición ----
# Requieren la encuesta (ESRU-EMOVI). El renglón del SESNSP se toma de la
# salida del script 10; las dos medidas del INEGI se estiman aquí con la misma
# especificación. Ambas ya están estandarizadas entre las 32 entidades, así
# que la escala es 1.
medidas <- list(); share_pre <- NA
if (HAY_EMOVI) {
  M <- leer_limpio("muestra_estatal")
  est <- readRDS(file.path(RUTAS$resultados, "estatal.rds"))
  PEND <- pendiente(M$r_ori, M$r_des, M$factor)
  p25_ses <- est$movilidad_absoluta$por_percentil[[2]]
  medidas <- list(`SESNSP cuatro delitos` = list(
    b3 = est$principal[[1]]$b3, se = est$principal[[1]]$se, p25 = p25_ses$efecto, se_p25 = p25_ses$se,
    F = est$evento_estatal$F, p = est$evento_estatal$p, p_perm = est$permutacion$p,
    escala_de = est$muestra$de_intensidad))

  for (nombre in names(INDICES)) {
    I <- INDICES[[nombre]]
    M$I <- as.numeric(I[as.character(M$p19)])
    M$dosis_I <- M$I * M$frac
    X <- cbind(const = 1, r_ori = M$r_ori, dosis = M$dosis_I, b3 = M$r_ori * M$dosis_I, bloque_fijos(M))
    m <- mco_agrupado(M$r_des, X, M$factor, M$p19)
    cl <- comb_lineal(m, c(dosis = 1, b3 = 0.25))
    ev <- estudio_eventos(M, intens_col = "I", escala_k = 1)
    pm <- permutar_intensidad(M, p_efecto = 0.25, intens_col = "I")
    medidas[[nombre]] <- list(b3 = m$coef[["b3"]], se = m$se[["b3"]], t = m$coef[["b3"]] / m$se[["b3"]],
                              p25 = cl$est * 100, se_p25 = cl$se * 100, F = ev$F, p = ev$p,
                              p_perm = pm$p, p_perm_p25 = pm$p_efecto, emd_pct = 2.8 * m$se[["b3"]] / PEND,
                              grupos_previos = ev$grupos_previos)
    x <- medidas[[nombre]]
    registrar(sprintf("  %-28s b3 %+.4f (%.4f)  p25 %+.2f (%.2f)  F %.2f p %.3f  perm b3 %.3f p25 %.3f",
                      nombre, x$b3, x$se, x$p25, x$se_p25, x$F, x$p, x$p_perm, x$p_perm_p25))
  }

  share_pre <- mean(fraccion_ventana(M$nac, 10, 18, 1990, 1997) > 0)
}

# Comprobaciones y salidas ----
comprobar("Las dos medidas del INEGI están estandarizadas entre las 32 entidades",
          all(sapply(INDICES, function(x) abs(mean(x)) < 1e-10 && abs(sd(x) - 1) < 1e-10)))
comprobar("Panel del INEGI completo: 32 entidades x 31 años", nrow(E) == 32 * 31)
R <- list(inegi = list(serie_nacional = serie, comparacion_sesnsp = comp_ses,
                       pre_90_97 = as.list(pre), post_07_17 = as.list(post),
                       corr_pre_post = cor(pre, post), media_estatal_pre = mean(pre), media_estatal_post = mean(post),
                       share_ventana_pre = share_pre,
                       medidas = medidas))
if (length(medidas)) guardar_tabla(do.call(rbind, lapply(names(medidas), function(n) data.frame(medida = n,
  b3 = medidas[[n]]$b3, se = medidas[[n]]$se, p25 = medidas[[n]]$p25, se_p25 = medidas[[n]]$se_p25,
  F = medidas[[n]]$F, p = medidas[[n]]$p))), "t9_tres_definiciones")
guardar_resultado("inegi", R)
escribir_log("13_inegi_estatal")
