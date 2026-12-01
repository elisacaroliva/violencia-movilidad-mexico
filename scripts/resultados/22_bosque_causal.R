# 22_bosque_causal.R — ¿hay grupos para los que la violencia sí cambió la
#                      movilidad? Heterogeneidad con un bosque causal
#
# Propósito
#   El efecto promedio del diseño municipal es pequeño y no significativo.
#   Un promedio cercano a cero puede esconder efectos de signo contrario en
#   grupos distintos (por ejemplo, hijos de comerciantes frente a hijos de
#   asalariados). Las divisiones por subgrupo elegidas a mano (script 10,
#   script 21) prueban pocas hipótesis; el bosque causal (Wager y Athey, 2018;
#   Athey, Tibshirani y Wager, 2019) busca la heterogeneidad en muchas
#   características a la vez sin que el investigador elija los cortes.
#
# Método
#   1. Se quitan a la variable de destino y a la dosis municipal (aumento o
#      nivel del INEGI x fracción de la ventana) los efectos fijos del diseño
#      (cohorte, entidad, cada uno por rango de origen, tamaño de localidad por
#      rango) y las características, por MCO ponderados (Frisch-Waugh-Lovell).
#      Así el bosque sólo ve la variación que identifica el efecto.
#   2. Bosque causal honesto (2 000 árboles, hojas de al menos 100 personas,
#      45% de la muestra por árbol) sobre 11 características del hogar de
#      origen. Cada persona recibe el efecto que predice un bosque entrenado
#      SIN su municipio (validación cruzada en 5 pliegues por municipio), para
#      que la predicción no use su propio resultado.
#   3. Pruebas (Chernozhukov et al., 2018): (a) calibración: si el efecto
#      predicho por encima de la media explica el resultado, el coeficiente de
#      heterogeneidad es positivo y significativo; (b) efectos por quintil del
#      efecto predicho (GATES) y la diferencia entre el quintil más alto y el
#      más bajo. Errores agrupados por municipio (y por entidad, como
#      robustez).
#   4. Permutación: se reasigna la violencia entre municipios de la misma
#      entidad y se repite todo con bosques más chicos. Si la heterogeneidad
#      observada no es mayor que la de las reasignaciones, el bosque está
#      ajustando ruido.
# Requiere el paquete grf. Con N_PERM_BOSQUE = 200 el módulo tarda del orden
# de una hora; con 0 se omite la permutación.
#
# Correspondencia con el artículo: cuadro 4, panel C, y anexo A.4.
# Salida: output/resultados/bosque_causal.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("22. BOSQUE CAUSAL: HETEROGENEIDAD DEL EFECTO MUNICIPAL")
if (!requireNamespace("grf", quietly = TRUE)) stop("Instala el paquete 'grf' (install.packages('grf'))")
exigir_poblacion_municipal()

# Parámetros del bosque ----
# ARBOLES_PERM: bosques más chicos para la prueba de permutación.
PLIEGUES <- 5; ARBOLES <- 2000; ARBOLES_PERM <- 400; HOJA <- 100
n_perm <- if (exists("N_PERM_BOSQUE")) N_PERM_BOSQUE else 200

# Datos y características ----
# Medidas municipales como en el script 14 y las 11 características del hogar
# de origen entre las que el bosque busca heterogeneidad. La escolaridad de
# los padres faltante se imputa con la mediana y se marca con una indicadora.
M <- leer_limpio("muestra_municipal")
inegi <- leer_limpio("inegi_municipal")
tdum <- dummies(M$tam, "t_"); for (cc in colnames(tdum)) M[[cc]] <- tdum[, cc]; TAMS <- colnames(tdum)
post <- inegi$post[match(M$mun, inegi$cvemun)]; pre <- inegi$pre[match(M$mun, inegi$cvemun)]
M$D_aum <- intraestatal(log1p(post) - log1p(pre), M$p19)
M$D_niv <- intraestatal(log1p(post), M$p19)
M <- M[!is.na(M$D_aum) & !is.na(M$D_niv), ]

num <- function(x) suppressWarnings(as.numeric(x))
p49 <- num(M$p49)
M$pad_negocio <- as.numeric(p49 %in% c(4, 5, 6)); M$pad_asalariado <- as.numeric(p49 %in% c(1, 2))
M$pad_jornalero <- as.numeric(p49 %in% 3); M$pad_seguro <- as.numeric(num(M$p45a) %in% 1)
M$indigena <- as.numeric(num(M$p111) %in% 1)
M$ed_pad_f <- ifelse(is.na(M$ed_pad), median(M$ed_pad, na.rm = TRUE), M$ed_pad); M$ed_pad_na <- as.numeric(is.na(M$ed_pad))
CARAC <- c(r_ori = "Rango de origen", mujer = "Mujer", rural = "Origen rural", ed_pad_f = "Escolaridad de los padres",
           ed_pad_na = "Escolaridad de los padres ignorada", tam = "Tamaño de localidad a los 14",
           pad_negocio = "Padre con negocio propio", pad_asalariado = "Padre asalariado", pad_jornalero = "Padre jornalero",
           pad_seguro = "Padre con seguridad social", indigena = "Habla lengua indígena")
X <- sapply(names(CARAC), function(v) as.numeric(M[[v]]))
w <- M$factor; mun <- M$mun; ent <- M$p19; frac <- M$frac

# 1. Residualización por MCO ponderados ----
# res() devuelve el residuo de una variable respecto de FE (efectos fijos y
# características). pl asigna cada municipio a uno de los cinco pliegues.
FE <- cbind(1, M$r_ori, bloque_fijos(M, tams = TAMS), X[, setdiff(names(CARAC), c("r_ori", "tam"))])
sw <- sqrt(w); qrF <- qr(FE * sw)
res <- function(v) qr.resid(qrF, v * sw) / sw
Yr <- res(M$r_des)
comprobar("Residuos de la variable de destino ortogonales a los efectos fijos (ponderados)",
          max(abs(crossprod(FE * sw, Yr * sw))) < 1e-6 * sqrt(sum((Yr * sw)^2)) * sqrt(max(colSums((FE * sw)^2))))
pl <- pliegues_por_grupo(mun, PLIEGUES)
comprobar("Ningún municipio aparece en más de un pliegue", all(tapply(pl, mun, function(x) length(unique(x))) == 1))
registrar(sprintf("  %s personas en %d municipios; pliegues de %s personas", format(nrow(M), big.mark = ","),
                  length(unique(mun)), paste(table(pl), collapse = "/")))

# 2 y 3. Funciones del bosque y de las pruebas ----
# bosque(): entrena un bosque causal sobre los residuos (Y.hat y W.hat en
# cero porque ya se quitaron los efectos fijos).
# fuera_de_muestra(): predice el efecto de cada persona con un bosque que no
# vio su pliegue; med es el efecto medio predicho dentro del pliegue.
# quintil_en_pliegue(): quintil del efecto predicho dentro de cada pliegue.
# pruebas(): calibración (coeficiente 'het') y GATES por quintil.
# permutar(): reasigna la medida entre municipios de la misma entidad.
bosque <- function(Tr, arboles, semilla, filas) {
  grf::causal_forest(X[filas, , drop = FALSE], Yr[filas], Tr[filas], Y.hat = 0, W.hat = 0, sample.weights = w[filas],
                     num.trees = arboles, sample.fraction = 0.45, min.node.size = HOJA, honesty = TRUE, seed = semilla)
}
fuera_de_muestra <- function(Tr, arboles, semilla = SEMILLA) {
  tau <- numeric(length(Tr)); med <- numeric(length(Tr))
  for (j in seq_len(PLIEGUES)) {
    a <- pl != j; b <- pl == j
    f <- bosque(Tr, arboles, semilla + j - 1, which(a))
    tau[b] <- predict(f, X[b, , drop = FALSE])$predictions
    med[b] <- sum(w[b] * tau[b]) / sum(w[b])
  }
  list(tau = tau, med = med)
}
quintil_en_pliegue <- function(tau) {
  q <- integer(length(tau))
  for (j in seq_len(PLIEGUES)) { b <- which(pl == j); r <- rank(tau[b], ties.method = "first"); q[b] <- floor((r - 1) * 5 / length(b)) }
  q
}
pruebas <- function(Tr, tau, med, grupos) {
  cal <- mco_agrupado(Yr, cbind(media = med * Tr, het = (tau - med) * Tr), w, grupos)
  q <- quintil_en_pliegue(tau)
  G <- sapply(0:4, function(j) Tr * (q == j)); colnames(G) <- paste0("g", 1:5)
  g <- mco_agrupado(Yr, G, w, grupos)
  dif <- comb_lineal(g, c(g1 = -1, g5 = 1))
  list(b_het = cal$coef[["het"]], se_het = cal$se[["het"]], b_media = cal$coef[["media"]], se_media = cal$se[["media"]],
       gates = unname(g$coef), gates_se = unname(g$se), q5_q1 = dif$est, q5_q1_se = dif$se, q = q)
}
permutar <- function(D) {
  t <- unique(data.frame(mun = mun, ent = ent, D = D))
  t$D <- ave(t$D, t$ent, FUN = function(s) s[sample.int(length(s))])
  t$D[match(mun, t$mun)]
}

# Estimación para cada medida ----
# Para el aumento y el nivel: efecto promedio sobre residuos, efectos
# predichos fuera de muestra, calibración, GATES, perfil de características
# en los quintiles extremos, efecto por decil de origen, permutación e
# importancia de las características.
SALIDA <- list(n = nrow(M), municipios = length(unique(mun)), caracteristicas = as.list(CARAC), pliegues = PLIEGUES,
               arboles = ARBOLES, hoja_minima = HOJA, n_perm = n_perm)
for (z in list(c("D_aum", "INEGI, aumento sobre 1990-2006"), c("D_niv", "INEGI, nivel 2007-17"))) {
  titulo(paste0("MEDIDA: ", z[2]))
  D <- M[[z[1]]]; K <- sd(D); esc <- K * 100           # a puntos de rango por d.e.
  Tr <- res(D * frac)
  ate <- mco_agrupado(Yr, cbind(dosis = Tr), w, mun)
  set.seed(SEMILLA)
  o <- fuera_de_muestra(Tr, ARBOLES)
  r <- pruebas(Tr, o$tau, o$med, mun); r_ent <- pruebas(Tr, o$tau, o$med, ent)
  registrar(sprintf("  Efecto promedio (MCO sobre residuos): %+.2f (%.2f) puntos de rango por d.e.", ate$coef[[1]] * esc, ate$se[[1]] * esc))
  registrar(sprintf("  Efecto predicho: d.e. %.2f; p5 %+.2f; p95 %+.2f", sd(o$tau) * esc, quantile(o$tau, 0.05) * esc, quantile(o$tau, 0.95) * esc))
  registrar(sprintf("  Calibración: heterogeneidad %+.3f (ee %.3f por municipio, %.3f por entidad); media %+.3f (%.3f)",
                    r$b_het, r$se_het, r_ent$se_het, r$b_media, r$se_media))
  registrar("  GATES por quintil del efecto predicho: ", paste(sprintf("Q%d %+.2f (%.2f)", 1:5, r$gates * esc, r$gates_se * esc), collapse = "  "))
  registrar(sprintf("  Q5 - Q1: %+.2f (%.2f)", r$q5_q1 * esc, r$q5_q1_se * esc))
  clan <- lapply(seq_along(CARAC), function(j) list(variable = CARAC[[j]],
    q1 = sum(w[r$q == 0] * X[r$q == 0, j]) / sum(w[r$q == 0]), q5 = sum(w[r$q == 4] * X[r$q == 4, j]) / sum(w[r$q == 4]),
    todos = sum(w * X[, j]) / sum(w)))
  for (cl in clan) registrar(sprintf("    %-38s Q1 %.3f  Q5 %.3f  todos %.3f", cl$variable, cl$q1, cl$q5, cl$todos))
  dec <- pmin(floor(M$r_ori * 10), 9)
  Gd <- sapply(0:9, function(j) Tr * (dec == j)); colnames(Gd) <- paste0("d", 1:10)
  gd <- mco_agrupado(Yr, Gd, w, mun)
  perfil <- lapply(1:10, function(j) list(decil = j, efecto = gd$coef[[j]] * esc, se = gd$se[[j]] * esc))
  registrar("  Efecto por decil de origen: ", paste(sprintf("%d %+.1f", 1:10, sapply(perfil, `[[`, "efecto")), collapse = "  "))

  perm <- list()
  if (n_perm > 0) {
    set.seed(SEMILLA + 999)
    oo <- fuera_de_muestra(Tr, ARBOLES_PERM, semilla = SEMILLA + 999); ro <- pruebas(Tr, oo$tau, oo$med, mun)
    nulo <- matrix(NA_real_, n_perm, 3)
    set.seed(SEMILLA)
    for (b in seq_len(n_perm)) {
      Tp <- res(permutar(D) * frac)
      op <- fuera_de_muestra(Tp, ARBOLES_PERM, semilla = SEMILLA + 1000 + b)
      rp <- pruebas(Tp, op$tau, op$med, mun)
      nulo[b, ] <- c(rp$b_het / rp$se_het, rp$q5_q1 / rp$q5_q1_se, sd(op$tau))
      if (b %% 25 == 0) registrar(sprintf("    permutación %d de %d", b, n_perm))
    }
    t_het <- ro$b_het / ro$se_het; t_q <- ro$q5_q1 / ro$q5_q1_se
    perm <- list(p_het = mean(nulo[, 1] >= t_het), p_q5_q1 = mean(nulo[, 2] >= t_q), p_dispersion = mean(nulo[, 3] >= sd(oo$tau)),
                 t_het = t_het, t_q5_q1 = t_q, nulo_t_het_p95 = unname(quantile(nulo[, 1], 0.95)),
                 nulo_de_tau_mediana = median(nulo[, 3]) * esc)
    registrar(sprintf("  Permutación (%d): p heterogeneidad %.3f; p Q5-Q1 %.3f; p dispersión %.3f", n_perm, perm$p_het,
                      perm$p_q5_q1, perm$p_dispersion))
  }
  f <- bosque(Tr, ARBOLES, SEMILLA, seq_len(nrow(M)))
  imp <- as.numeric(grf::variable_importance(f)); ord <- order(-imp)
  importancia <- lapply(ord, function(j) list(variable = CARAC[[j]], peso = imp[j]))
  registrar("  Importancia de las características: ", paste(sprintf("%s %.2f", CARAC[ord], imp[ord]), collapse = "; "))

  SALIDA[[z[1]]] <- list(etiq = z[2], de = K, ate = ate$coef[[1]] * esc, ate_se = ate$se[[1]] * esc,
                         tau_de = sd(o$tau) * esc, tau_p5 = unname(quantile(o$tau, 0.05)) * esc,
                         tau_p95 = unname(quantile(o$tau, 0.95)) * esc,
                         calibracion = list(b = r$b_het, se = r$se_het, se_por_entidad = r_ent$se_het),
                         gates = r$gates * esc, gates_se = r$gates_se * esc, q5_q1 = r$q5_q1 * esc, q5_q1_se = r$q5_q1_se * esc,
                         permutacion = perm, perfil_extremos = clan, efecto_por_decil_origen = perfil, importancia = importancia)
}

# Comprobación y salida ----
# Frisch-Waugh-Lovell: el coeficiente de la dosis en el modelo completo es
# exactamente el de la regresión de residuo sobre residuo.
X14 <- cbind(const = 1, r_ori = M$r_ori, trat = M$D_aum * frac, bloque_fijos(M, tams = TAMS),
             X[, setdiff(names(CARAC), c("r_ori", "tam"))])
m14 <- mco_agrupado(M$r_des, X14, w, mun)
comprobar("El efecto promedio sobre residuos reproduce el del modelo completo (Frisch-Waugh-Lovell)",
          abs(m14$coef[["trat"]] * sd(M$D_aum) * 100 - SALIDA$D_aum$ate) < 1e-6,
          sprintf("(%.6f frente a %.6f)", m14$coef[["trat"]] * sd(M$D_aum) * 100, SALIDA$D_aum$ate))
guardar_resultado("bosque_causal", list(bosque_causal = SALIDA))
escribir_log("22_bosque_causal")
