# 10_disenio_estatal.R — diseño estatal: descriptivos, triple diferencia,
#                        potencia, permutación, estudio de eventos,
#                        heterogeneidad y efectos sobre niveles
#
# Pregunta
#   ¿La exposición a la violencia del crimen organizado entre los 10 y los 18
#   años cambió cuánto depende la posición adulta de la del hogar de origen?
#
# Modelo (triple diferencia sobre la pendiente rango-rango)
#   r_des = b1 r_ori + b2 D + b3 (r_ori x D) + a(e) + g(c)
#           + a(e) x r_ori + g(c) x r_ori + error
#   D = I(e) x phi(c): intensidad de la entidad a los 14 años por la fracción
#   de la ventana 10-18 posterior a 2007. La pendiente pasa a ser b1 + b3 D, de
#   modo que b3 mide el cambio de la persistencia por unidad de dosis. Los
#   términos a(e) x r_ori absorben las diferencias permanentes de persistencia
#   entre entidades; g(c) x r_ori, la tendencia generacional. El efecto sobre el
#   rango esperado de quien nace en el percentil p es b2 + p b3.
#   MCO ponderados por el factor de expansión; errores agrupados por entidad.
#   b3 se reporta por desviación estándar de I(e) entre entidades.
#
# Qué produce
#   A. Tamaños de muestra y pendiente base.       B. Cuadro de descriptivos.
#   C. Resultado principal y robustez.            D. Camino de especificación.
#   E. Efecto mínimo detectable (EMD = 2.8 x ee: 5 % de significancia y 80 %
#      de potencia).                              F. Prueba de aleatorización.
#   G. Estudio de eventos.                        H. Heterogeneidad.
#   I. Efectos de la dosis sobre niveles (escolaridad, activos, migración).
#   J. Por qué fallan las comparaciones simples (entre entidades y entre
#      cohortes).                                 K. Efecto por percentil de origen.
#
# Correspondencia con el artículo: B = cuadro 1; C y D = cuadro 6; G = figura
# 2, panel a; J = sección 4.1; K = figura 3 (serie estatal). Los encabezados
# que se imprimen en el log usan las letras A a K de este script.
#
# Salida: output/resultados/estatal.rds y .json; tablas en output/tablas

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()

# Datos y escala ----
# df: todos los encuestados con rangos y dosis; M: muestra analítica (viven en
# su entidad de los 14 años). K es la d.e. de la intensidad entre entidades:
# los coeficientes se multiplican por K para leerse como el efecto de una d.e.
# de intensidad. PEND es la pendiente rango-rango sin controles.
df <- leer_limpio("emovi_construida")
M <- leer_limpio("muestra_estatal")
panel <- leer_limpio("panel_sesnsp")
intens <- leer_limpio("intensidad_estatal")
escala <- function(d) sd(tapply(d$intens, d$p19, function(x) x[1]))
K <- escala(M)
PEND <- pendiente(M$r_ori, M$r_des, M$factor)
R <- list(semilla = SEMILLA)

# A. Muestra ----
titulo("A. MUESTRA")
R$muestra <- list(n_total = nrow(df), n_analitica = nrow(M), entidades = length(unique(M$p19)),
                  nac_min = min(M$nac), nac_max = max(M$nac), pendiente_base = PEND,
                  de_intensidad = K,
                  municipios_origen = sum(!is.na(suppressWarnings(as.numeric(M$p20_COD))) &
                                            suppressWarnings(as.numeric(M$p20_COD)) >= 1001 &
                                            suppressWarnings(as.numeric(M$p20_COD)) <= 32999))
registrar(sprintf("  n = %d (analítica %d), pendiente base %.4f, d.e. intensidad %.4f",
                  nrow(df), nrow(M), PEND, K))

# B. Estadísticas descriptivas ----
# Medias ponderadas de expuestos (alguna parte de la ventana 10-18 después de
# 2007) y no expuestos. Si los grupos se parecen en origen e intensidad pero
# difieren en escolaridad y corresidencia, es porque esas variables cambian con
# la edad, no por la violencia.
titulo("B. CUADRO 1 — ESTADÍSTICAS DESCRIPTIVAS (ponderadas)")
# wstat(): media y desviación estándar ponderadas por el factor de expansión.
wstat <- function(x, w) {
  x <- suppressWarnings(as.numeric(x)); ok <- !is.na(x); x <- x[ok]; w <- w[ok]
  m <- sum(w * x) / sum(w)
  c(media = m, de = sqrt(sum(w * (x - m)^2) / sum(w)), n = sum(ok))
}
VARS <- c(r_ori = "Rango de origen", r_des = "Rango de destino", r_des_ed = "Rango de escolaridad",
          ed_yo = "Años de escolaridad", ed_pad = "Años de escolaridad del padre más escolarizado",
          intens = "Intensidad de violencia de la entidad (2007-2017)",
          frac = "Fracción de la ventana formativa después de 2007",
          dosis = "Dosis (intensidad x fracción)", mujer = "Mujer",
          rural = "Origen rural (localidad < 2 500)", corresid = "Corresidente con los padres")
exp_ <- M$frac > 0
t1 <- do.call(rbind, lapply(names(VARS), function(v) {
  a <- wstat(M[[v]], M$factor); a1 <- wstat(M[[v]][exp_], M$factor[exp_]); a0 <- wstat(M[[v]][!exp_], M$factor[!exp_])
  data.frame(variable = v, etiqueta = VARS[[v]], media = a[1], de = a[2], n = a[3],
             media_expuestos = a1[1], media_no_expuestos = a0[1], dif = a1[1] - a0[1])
}))
guardar_tabla(t1, "t1_descriptivas")
print(t1[, c("variable", "media", "de", "n", "dif")], digits = 3, row.names = FALSE)
R$descriptivas <- list(n_expuestos = sum(exp_), share_expuestos = mean(exp_))

# C. Resultado principal y robustez ----
# (1) modelo completo; (2) sin quienes viven con sus padres, cuyo hogar actual
# es en parte el de origen; (3) con migrantes entre entidades, asignando la
# dosis por la entidad a los 14 (previa al tratamiento); (4) dosis construida
# solo con homicidio; (5) errores agrupados por año de nacimiento.
titulo("C. CUADRO 2 — RESULTADO PRINCIPAL")
# ddd() estima la triple diferencia (igual que ddd_estatal() en funciones.R).
# fila() la estima en una muestra y devuelve b3 por d.e. de intensidad, su
# error estándar, el intervalo de 95 %, el efecto mínimo detectable y ese
# efecto como proporción de la pendiente base de la muestra.
ddd <- function(d, extra = NULL, cl = "p19", y = "r_des") {
  X <- cbind(const = 1, r_ori = d$r_ori, dosis = d$dosis, b3 = d$r_ori * d$dosis, bloque_fijos(d), extra)
  mco_agrupado(d[[y]], X, d$factor, d[[cl]])
}
fila <- function(nombre, d, cl = "p19", y = "r_des", esc = NULL) {
  m <- ddd(d, cl = cl, y = y)
  k <- if (is.null(esc)) K else esc
  b <- m$coef[["b3"]] * k; se <- m$se[["b3"]] * k
  registrar(sprintf("  %-48s %+9.4f %8.4f %+7.2f %7d", nombre, b, se, b / se, nrow(d)))
  list(nombre = nombre, b3 = b, se = se, t = b / se, n = nrow(d), ic_bajo = b - 1.96 * se,
       ic_alto = b + 1.96 * se, emd = 2.8 * se, emd_pct = 2.8 * se / pendiente(d$r_ori, d$r_des, d$factor))
}
t2 <- list()
t2[[1]] <- fila("(1) Baseline", M)
B0 <- t2[[1]]$b3; SE0 <- t2[[1]]$se
t2[[2]] <- fila("(2) Excluding co-residents", M[M$corresid == 0, ])
t2[[3]] <- fila("(3) Including inter-state migrants", df[df$p19 <= 32, ])
# Especificación (4): la intensidad se recalcula solo con homicidio doloso y
# la escala es la d.e. de esa nueva intensidad.
Mh <- M; Mh$intens <- intens$intens_hom[match(Mh$p19, intens$cve)]; Mh$dosis <- Mh$intens * Mh$frac
Mh <- Mh[!is.na(Mh$dosis), ]
t2[[4]] <- fila("(4) Dose from intentional homicide only", Mh, esc = escala(Mh))
t2[[5]] <- fila("(5) Clustering by birth year instead of state", M, cl = "nac")
guardar_tabla(filas_a_df(t2), "t2_principal")
# Comprobaciones econométricas del modelo principal: que los coeficientes de
# interés se identifiquen, que el residuo ponderado tenga media cero y cuánta
# variación de la dosis queda después de los efectos fijos.
m_princ <- ddd(M)
comprobar("Dosis y rango x dosis estimables (no colineales con los efectos fijos)", sin_alias(m_princ, c("dosis", "b3")))
comprobar("Residuo ponderado con media cero (la constante está en el modelo)",
          abs(sum(M$factor * m_princ$resid) / sum(M$factor)) < 1e-8)
comprobar("Cada encuestado pertenece a una sola entidad de origen", m_princ$G == length(unique(M$p19)))
diagnostico("Conglomerados para los errores estándar",
            sprintf("(%d entidades; encuestados por entidad: mínimo %d, mediana %d, máximo %d)", m_princ$G,
                    min(table(M$p19)), as.integer(median(table(M$p19))), max(table(M$p19))))
FE_est <- cbind(1, M$r_ori, bloque_fijos(M))
diagnostico("Varianza de la dosis que no absorben los efectos fijos (variación identificadora)",
            sprintf("(dosis %.1f%%; rango x dosis %.1f%%)", 100 * varianza_residual(M$dosis, FE_est, M$factor),
                    100 * varianza_residual(M$r_ori * M$dosis, FE_est, M$factor)))
# Equilibrio: la dosis no debería predecir características fijadas antes de la
# exposición (escolaridad de los padres, origen rural, sexo), condicionando en
# los efectos fijos de entidad y de año de nacimiento.
for (z in list(c("ed_pad", "Escolaridad de los padres"), c("rural", "Origen rural"), c("mujer", "Mujer"))) {
  d <- M[!is.na(M[[z[1]]]), ]
  mb <- mco_agrupado(as.numeric(d[[z[1]]]), cbind(const = 1, dosis = d$dosis, dummies(as.integer(d$p19), "e_"),
                                                   dummies(as.integer(d$nac), "c_")), d$factor, d$p19)
  diagnostico(paste0("Equilibrio de la dosis: ", z[2]),
              sprintf("(coeficiente por d.e. de intensidad %+.3f, ee %.3f, p = %.3f)", mb$coef[["dosis"]] * K,
                      mb$se[["dosis"]] * K, pval_normal(mb$coef[["dosis"]], mb$se[["dosis"]])))
}

R$principal <- t2

# D. Camino de especificación ----
# Qué absorbe cada bloque de controles. Sin la interacción año de nacimiento x
# rango, b3 recoge la tendencia generacional de la persistencia, que es
# anterior al repunte, y la atribuye a la violencia.
titulo("D. CAMINO DE ESPECIFICACIÓN")
E <- dummies(as.integer(M$p19), "e_"); C <- dummies(as.integer(M$nac), "c_")
ri <- E * M$r_ori; colnames(ri) <- paste0("ri_", colnames(E))
rc <- C * M$r_ori; colnames(rc) <- paste0("rc_", colnames(C))
capa <- function(nombre, piezas) {
  X <- cbind(const = 1, r_ori = M$r_ori, dosis = M$dosis, b3 = M$r_ori * M$dosis, piezas)
  m <- mco_agrupado(M$r_des, X, M$factor, M$p19)
  b <- m$coef[["b3"]] * K; se <- m$se[["b3"]] * K
  registrar(sprintf("  %-52s %+9.4f %8.4f %+7.2f", nombre, b, se, b / se))
  list(nombre = nombre, b3 = b, se = se, t = b / se)
}
R$capas <- list(capa("(1) No controls", NULL),
                capa("(2) + state and birth-year fixed effects", cbind(E, C)),
                capa("(3) + state x origin rank", cbind(E, C, ri)),
                capa("(4) + birth-year x origin rank (full model)", cbind(E, C, ri, rc)))
comprobar("La última capa del camino de especificación es el modelo principal", abs(R$capas[[4]]$b3 - t2[[1]]$b3) < 1e-10)
guardar_tabla(filas_a_df(R$capas), "t3_capas")

# E. Potencia ----
# Efecto mínimo detectable (EMD) con 5 % de significancia y 80 % de potencia:
# 2.8 errores estándar. Se reporta por unidad de dosis y por d.e. de
# intensidad, y como porcentaje de la pendiente base.
titulo("E. POTENCIA")
R$potencia <- list(se_unidad = SE0 / K, emd_unidad = 2.8 * SE0 / K, emd_unidad_pct = 2.8 * SE0 / K / PEND,
                   se_de = SE0, emd_de = 2.8 * SE0, emd_de_pct = 2.8 * SE0 / PEND)
registrar(sprintf("  EMD = %.4f = %.1f%% de la pendiente base", 2.8 * SE0, 100 * 2.8 * SE0 / PEND))

# F. Inferencia por permutación ----
# Con 31 entidades los errores agrupados pueden subestimar la incertidumbre.
# La prueba reasigna al azar la intensidad entre entidades (ver
# permutar_intensidad() en funciones.R) y compara el b3 observado con la
# distribución de b3 bajo esas reasignaciones.
titulo("F. INFERENCIA POR PERMUTACIÓN (reasignación de la intensidad entre entidades)")
pm <- permutar_intensidad(M)
R$permutacion <- list(b3 = unname(pm$real[1]) * K, p = pm$p, nulo_bajo = unname(pm$q[1]) * K,
                      nulo_alto = unname(pm$q[2]) * K, n_perm = N_PERM)
registrar(sprintf("  b3 = %+.4f   p de permutación = %.3f   nulo 95%% = [%+.4f, %+.4f]",
                  R$permutacion$b3, pm$p, R$permutacion$nulo_bajo, R$permutacion$nulo_alto))

comprobar("La permutación reproduce el b3 del modelo (misma estimación por Frisch-Waugh-Lovell)",
          abs(R$permutacion$b3 - t2[[1]]$b3) < 1e-8)
diagnostico("Distribución de b3 bajo reasignaciones al azar de la intensidad",
            sprintf("(media %+.4f, d.e. %.4f; la d.e. es comparable al error agrupado %.4f)",
                    mean(pm$nulo[, 1]) * K, sd(pm$nulo[, 1]) * K, t2[[1]]$se))

# G. Estudio de eventos ----
# Coeficiente de rango x intensidad por grupo de año de nacimiento, con los
# nacidos en 1979-82 como referencia. Los grupos sin exposición sirven para
# probar tendencias previas.
titulo("G. ESTUDIO DE EVENTOS (referencia: nacidos 1979-82)")
R$evento_estatal <- estudio_eventos(M, escala_k = K)
print(filas_a_df(R$evento_estatal$coef), digits = 3, row.names = FALSE)
registrar(sprintf("  Prueba conjunta de tendencias previas: F = %.3f  p = %.3f",
                  R$evento_estatal$F, R$evento_estatal$p))
comprobar("Hay al menos dos grupos previos al repunte para probar tendencias previas",
          length(R$evento_estatal$grupos_previos) >= 2, sprintf("(%s)", paste(R$evento_estatal$grupos_previos, collapse = ", ")))
comprobar("El grupo de referencia del estudio de eventos no tiene dosis", all(M$dosis[grupo_nac(M$nac) == "g3"] == 0))
guardar_tabla(filas_a_df(R$evento_estatal$coef), "t4_evento_estatal")

# H. Heterogeneidad ----
# El modelo completo en submuestras y con el rango de escolaridad como
# destino. Con 31 entidades, un t aislado mayor que 2 en un subgrupo no es
# evidencia por sí solo.
titulo("H. HETEROGENEIDAD")
het <- list(
  list("Women", M[M$mujer == 1, ]), list("Men", M[M$mujer == 0, ]),
  list("Rural origin", M[M$rural == 1, ]), list("Urban origin", M[M$rural == 0, ]),
  list("Origin in Q1-Q2", M[M$q_ori <= 2, ]), list("Origin in Q4-Q5", M[M$q_ori >= 4, ]))
R$heterogeneidad <- lapply(het, function(h) tryCatch(fila(h[[1]], h[[2]]), error = function(e) {
  registrar("  ", h[[1]], ": no estimable (", conditionMessage(e), ")"); NULL }))
R$heterogeneidad[[length(R$heterogeneidad) + 1]] <- fila("Outcome: schooling rank", M[!is.na(M$r_des_ed), ], y = "r_des_ed")
guardar_tabla(filas_a_df(Filter(Negate(is.null), R$heterogeneidad)), "t5_heterogeneidad")

# I. Efectos sobre niveles (primera etapa) ----
# ¿Movió la dosis el NIVEL de algo? Años de escolaridad, índice de activos de
# destino y migración entre entidades, con efectos fijos de entidad y de año
# de nacimiento. La cota superior del intervalo dice cuánto daño en niveles es
# compatible con los datos.
titulo("I. PRIMERA ETAPA")
R$primera_etapa <- lapply(list(c("Years of schooling", "ed_yo"), c("Destination asset index (level)", "idx_des"),
                               c("Inter-state migration", "migro")), function(z) {
  d <- if (z[2] == "migro") df[df$p19 <= 32, ] else M
  d <- d[!is.na(suppressWarnings(as.numeric(d[[z[2]]]))), ]
  X <- cbind(const = 1, dosis = d$dosis, dummies(as.integer(d$p19), "e_"), dummies(as.integer(d$nac), "c_"))
  m <- mco_agrupado(as.numeric(d[[z[2]]]), X, d$factor, d$p19)
  k <- escala(d); b <- m$coef[["dosis"]] * k; se <- m$se[["dosis"]] * k
  registrar(sprintf("  %-40s %+9.4f %8.4f", z[1], b, se))
  list(desenlace = z[1], b = b, se = se, t = b / se, n = nrow(d), cota_sup = b + 1.96 * se)
})
guardar_tabla(filas_a_df(R$primera_etapa), "t6_primera_etapa")

# J. Por qué fallan las comparaciones simples ----
# (1) Entre entidades: correlación entre la pendiente de cada entidad (con al
# menos 100 encuestados) y su intensidad, con intervalo por la transformación
# de Fisher. (2) Entre cohortes: pendiente por banda de año de nacimiento.
# Ninguna de las dos separa la violencia de otras diferencias permanentes
# entre entidades o de la tendencia generacional; por eso el diseño usa la
# triple diferencia.
titulo("J. COMPARACIONES SIMPLES: ENTRE ENTIDADES Y ENTRE COHORTES")
ce <- do.call(rbind, lapply(split(M, M$p19), function(s) {
  if (nrow(s) < 100) return(NULL)
  data.frame(e = s$p19[1], n = nrow(s), pend = pendiente(s$r_ori, s$r_des, s$factor), I = s$intens[1])
}))
r <- cor(ce$pend, ce$I); zf <- atanh(r); sez <- 1 / sqrt(nrow(ce) - 3)
R$corr_entidades <- list(r = r, n = nrow(ce), ic_bajo = tanh(zf - 1.96 * sez), ic_alto = tanh(zf + 1.96 * sez))
registrar(sprintf("  Correlación pendiente-intensidad: %+.3f [%+.3f, %+.3f], %d entidades",
                  r, R$corr_entidades$ic_bajo, R$corr_entidades$ic_alto, nrow(ce)))
bandas <- list(c(1959, 1966), c(1967, 1974), c(1975, 1984), c(1985, 1991), c(1992, 1998))
R$pendiente_por_cohorte <- lapply(bandas, function(b) {
  s <- M[M$nac >= b[1] & M$nac <= b[2], ]
  list(banda = paste0(b[1], "-", b[2]), n = nrow(s), pendiente = pendiente(s$r_ori, s$r_des, s$factor),
       share_expuesto = mean(s$frac > 0))
})
print(filas_a_df(R$pendiente_por_cohorte), digits = 3, row.names = FALSE)

# K. Efecto por percentil de origen ----
# Efecto de la dosis sobre el rango esperado de quien nace en el percentil p,
# b2 + p b3, en puntos de rango (0-100) por d.e. de intensidad.
titulo("K. EFECTO SOBRE EL RANGO ESPERADO POR PERCENTIL DE ORIGEN")
m0 <- ddd(M)
R$movilidad_absoluta <- list(por_percentil = lapply(c(0.10, 0.25, 0.50, 0.75, 0.90), function(p) {
  cl <- comb_lineal(m0, c(dosis = 1, b3 = p))
  b <- cl$est * K * 100; se <- cl$se * K * 100
  list(percentil = p, efecto = b, se = se, t = b / se, ic_bajo = b - 1.96 * se, ic_alto = b + 1.96 * se, emd = 2.8 * se)
}))
print(filas_a_df(R$movilidad_absoluta$por_percentil), digits = 3, row.names = FALSE)
# Variante con la ventana de 14 a 17 años, que se usa para la comparación con
# el referente de EE. UU. (Sharkey y Torrats-Espinosa, 2017).
M2 <- M; M2$frac <- fraccion_ventana(M2$nac, 14, 17); M2$dosis <- M2$intens * M2$frac
m2 <- ddd(M2); cl2 <- comb_lineal(m2, c(dosis = 1, b3 = 0.25)); K2 <- escala(M2)
# Referencia externa: Sharkey y Torrats-Espinosa (2017) estiman, con variables
# instrumentales en condados de EE. UU., el efecto de la violencia sobre el
# rango esperado de quien nace en el percentil 25.
R$movilidad_absoluta$escala <- "puntos de rango (0-100) por d.e. de la intensidad entre entidades"
R$movilidad_absoluta$referencia_sharkey <- list(p25_iv_homicidio = SHARKEY, p25_iv_delito_violento = -1.79,
                                                cita = "Sharkey y Torrats-Espinosa 2017, J Urban Econ 102:22-33")
R$movilidad_absoluta$ventana_14_17 <- list(efecto_p25 = cl2$est * K2 * 100, se_p25 = cl2$se * K2 * 100,
                                           b3 = m2$coef[["b3"]] * K2, se_b3 = m2$se[["b3"]] * K2,
                                           share_expuesto = mean(M2$frac > 0))
registrar(sprintf("  Ventana 14-17 (Sharkey): p25 %+.2f (%.2f)", R$movilidad_absoluta$ventana_14_17$efecto_p25,
                  R$movilidad_absoluta$ventana_14_17$se_p25))

guardar_resultado("estatal", R)
escribir_log("10_disenio_estatal")
