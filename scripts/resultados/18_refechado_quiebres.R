# 18_refechado_quiebres.R — ¿y si la violencia no empezó en 2007 en todas las
#                           entidades? Dosis con el año de quiebre de cada
#                           régimen o de cada entidad
#
# Propósito
#   La dosis del diseño estatal supone un calendario común: la exposición
#   empieza en 2007 en todas las entidades. Pero la guerra contra el
#   narcotráfico llegó a distintos lugares en distintos años (Chihuahua y
#   Sinaloa antes; Tamaulipas, Veracruz o Guanajuato después). Si el año
#   correcto difiere, una parte de las personas "tratadas" no lo estuvo y
#   viceversa, lo que atenúa b3. Aquí se fecha el inicio con los datos.
#
# Método
#   1. Para cada trayectoria estandarizada del índice de violencia (1997-2017)
#      se busca el año tau que mejor separa dos niveles: se ajusta
#      y_t = a + d 1(t >= tau) para cada tau entre 2001 y 2015 (al menos cuatro
#      años de cada lado) y se elige el de menor suma de cuadrados de los
#      residuos. Se hace para la trayectoria media de cada conglomerado del
#      script 12 y para cada entidad por separado.
#   2. Con cada calendario (común 2007; por conglomerado; por entidad) se
#      recalculan la intensidad (índice medio de tau a 2017) y la fracción de
#      la ventana 10-18 posterior a tau, y se reestima la triple diferencia.
#   3. Estudio de eventos con el calendario por conglomerado: las cohortes que
#      no tuvieron exposición con ese calendario sirven para probar tendencias
#      previas.
#
# Correspondencia con el artículo: sección 5.6.
# Salida: output/resultados/redatado.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("18. DOSIS REFECHADA CON EL AÑO DE QUIEBRE")

# Datos ----
panel <- leer_limpio("panel_sesnsp")
cg <- readRDS(file.path(RUTAS$clean, "conglomerados.rds"))$ward     # del script 12
W <- tapply(panel$indice, list(panel$cve, panel$year), mean)
anios <- as.integer(colnames(W))
Fm <- t(apply(W, 1, function(x) (x - mean(x)) / sd(x)))           # forma de cada trayectoria

# quiebre(): para cada año candidato tau ajusta un cambio de nivel,
# y_t = a + d 1(t >= tau), y elige el tau con menor suma de cuadrados de los
# residuos (SSR). Devuelve tau, el salto d y la SSR de cada candidato.
quiebre <- function(y, lo = 2001, hi = 2015) {
  perfil <- sapply(lo:hi, function(tau) {
    d <- as.numeric(anios >= tau); sum(lm.fit(cbind(1, d), y)$residuals^2)
  })
  names(perfil) <- lo:hi
  tau <- (lo:hi)[which.min(perfil)]
  delta <- unname(coef(lm.fit(cbind(1, as.numeric(anios >= tau)), y))[2])
  list(tau = tau, delta = delta, perfil = perfil)
}

# A. Quiebre de cada conglomerado ----
# Se reporta también el segundo mejor año y cuánto empeora la SSR, como
# medida de qué tan bien definido está el quiebre.
titulo("A. QUIEBRE DE CADA CONGLOMERADO")
tau_cg <- list(); info_cg <- list()
for (g in sort(unique(cg))) {
  ent <- names(cg)[cg == g]
  q <- quiebre(colMeans(Fm[ent, , drop = FALSE]))
  orden <- order(q$perfil)
  info_cg[[as.character(g)]] <- list(tau = q$tau, delta = q$delta, n = length(ent),
                                     segundo = as.integer(names(q$perfil)[orden[2]]),
                                     brecha_ssr = q$perfil[[orden[2]]] - q$perfil[[orden[1]]],
                                     entidades = ABREV_ENT[as.integer(ent)])
  tau_cg[[as.character(g)]] <- q$tau
  registrar(sprintf("  Conglomerado %d (%d entidades): quiebre %d (segundo mejor %d; diferencia de SSR %.2f), salto %+.2f d.e.",
                    g, length(ent), q$tau, info_cg[[as.character(g)]]$segundo, info_cg[[as.character(g)]]$brecha_ssr, q$delta))
}

# B. Quiebre de cada entidad ----
titulo("B. QUIEBRE DE CADA ENTIDAD")
te <- do.call(rbind, lapply(rownames(Fm), function(e) {
  q <- quiebre(Fm[e, ])
  data.frame(cve = as.integer(e), ent = ABREV_ENT[as.integer(e)], cg = unname(cg[e]), tau = q$tau, delta = q$delta)
}))
te <- te[order(te$tau, te$cve), ]
registrar("  Entidades por año de quiebre: ", paste(names(table(te$tau)), table(te$tau), sep = ": ", collapse = "; "))
for (g in sort(unique(cg))) {
  s <- te[te$cg == g, ]
  registrar(sprintf("  Conglomerado %d: quiebres por entidad entre %d y %d (mediana %.0f)", g, min(s$tau), max(s$tau), median(s$tau)))
}
diagnostico("Entidades cuyo índice sube en su año de quiebre", sprintf("(%d de %d)", sum(te$delta > 0), nrow(te)))

# Secciones C y D: estimaciones con la encuesta (ESRU-EMOVI).
EST <- list(); ev <- list(coef = list(), grupos_previos = character(0), F = NA, p = NA)
if (HAY_EMOVI) {
M <- leer_limpio("muestra_estatal")

# C. Triple diferencia con cada calendario ----
# CAL guarda, para cada calendario, el año de inicio de cada entidad.
# version() rehace la intensidad, la fracción de la ventana y la dosis de la
# muestra con ese calendario.
titulo("C. TRIPLE DIFERENCIA CON CADA CALENDARIO")
# Intensidad: índice medio (sin estandarizar) de tau a 2017 en cada entidad.
intensidad <- function(taus) sapply(rownames(W), function(e) mean(W[e, anios >= taus[[e]] & anios <= 2017]))
fraccion_tau <- function(nac, tau) mapply(function(n, t) sum((n + 10):(n + 18) >= t) / 9, nac, tau)
ents <- rownames(W)
CAL <- list(comun = list("Calendario común 2007 (original)", setNames(as.list(rep(2007, length(ents))), ents)),
            cg = list("Refechada por conglomerado", setNames(lapply(ents, function(e) tau_cg[[as.character(cg[[e]])]]), ents)),
            ent = list("Refechada por entidad", setNames(as.list(te$tau[match(as.integer(ents), te$cve)]), ents)))
PEND <- pendiente(M$r_ori, M$r_des, M$factor)
version <- function(clave) {
  taus <- CAL[[clave]][[2]]; I <- intensidad(taus)
  d <- M
  d$intens <- unname(I[as.character(d$p19)])
  d$frac <- fraccion_tau(d$nac, unlist(taus[as.character(d$p19)]))
  d$dosis <- d$intens * d$frac
  d
}
EST <- list()
for (clave in names(CAL)) {
  d <- version(clave); K <- escala_intensidad(d)
  m <- ddd_estatal(d)
  b <- m$coef[["b3"]] * K; se <- m$se[["b3"]] * K
  EST[[length(EST) + 1]] <- list(dosis = CAL[[clave]][[1]], b3 = b, se = se, t = b / se, emd_pct = 2.8 * se / PEND,
                                 K = K, n = nrow(d), expuestos = mean(d$frac > 0))
  registrar(sprintf("  %-36s b3 %+.4f (%.4f)  t %+.2f  EMD %.1f%%  expuestos %.1f%%", CAL[[clave]][[1]], b, se, b / se,
                    100 * 2.8 * se / PEND, 100 * mean(d$frac > 0)))
}
comprobar("Con el calendario común se reproduce la dosis original (intensidad 2007-2017 x fracción después de 2007)",
          max(abs(version("comun")$dosis - M$dosis)) < 1e-10)

# D. Estudio de eventos con el calendario por conglomerado ----
titulo("D. ESTUDIO DE EVENTOS CON EL CALENDARIO POR CONGLOMERADO")
d <- version("cg")
ev <- estudio_eventos(d, intens_col = "intens", cl = "p19", escala_k = escala_intensidad(d))
for (e in ev$coef) registrar(sprintf("  %-8s %+.4f (%.4f)%s", e$grupo, e$b, e$se, if (isTRUE(e$ref)) "  referencia" else if (e$previo) "  sin exposición" else ""))
registrar(sprintf("  Tendencias previas (%s): F = %.2f, p = %.3f", paste(ev$grupos_previos, collapse = ", "), ev$F, ev$p))
}

# Salidas ----
guardar_tabla(te, "quiebres_entidad")
if (length(EST)) guardar_tabla(filas_a_df(EST), "tf1_dosis_refechada")
R <- list(redatado = list(quiebre_por_conglomerado = info_cg, quiebre_por_entidad = te, estimaciones = EST,
                          evento_refechado = list(coef = ev$coef, grupos_previos = ev$grupos_previos, F = ev$F, p = ev$p)))
guardar_resultado("redatado", R)
escribir_log("18_refechado_quiebres")
