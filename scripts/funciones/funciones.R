# funciones.R — herramientas econométricas y de medición que usan todos los
#               scripts del proyecto
#
# Este archivo no produce resultados por sí mismo. Reúne las piezas que se
# repiten en todo el análisis, para que cada estimación del artículo use
# exactamente la misma definición de rangos, efectos fijos, errores estándar y
# pruebas:
#
#   1. Utilidades de registro y guardado.
#   2. Construcción de variables indicadoras y del bloque de efectos fijos.
#   3. Mínimos cuadrados ponderados con errores agrupados, combinaciones
#      lineales y pruebas F conjuntas.
#   4. Medición: rangos percentiles ponderados, índice de activos por
#      componentes principales, fracción de la ventana formativa expuesta.
#   5. Inferencia por permutación y estudio de eventos del diseño de triple
#      diferencia.
#   6. Lectura de los microdatos de defunciones del INEGI.

# 1. Utilidades ----
# Estandarización. sd_pob() es la desviación estándar "poblacional" (dividida
# entre n); se usa solo para estandarizar variables espaciales, donde el
# estadístico de Moran se define con esa normalización. En todo lo demás se
# usa sd() (dividida entre n - 1). zscore() y zscore_pob() restan la media y
# dividen entre la desviación correspondiente. pval_normal() da el valor p
# bilateral de un coeficiente con su error estándar, bajo la normal.
sd_pob <- function(x) sqrt(mean((x - mean(x, na.rm = TRUE))^2, na.rm = TRUE))
zscore <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
zscore_pob <- function(x) (x - mean(x, na.rm = TRUE)) / sd_pob(x)
pval_normal <- function(b, se) 2 * pnorm(-abs(b / se))

# Registro de la corrida. registrar() imprime un renglón en la consola y lo
# guarda en el log del script; titulo() escribe un encabezado de sección.
# iniciar_log() vacía el log y la lista de comprobaciones al empezar cada
# script; escribir_log() los guarda en output/logs.
registrar <- function(...) {
  s <- paste0(...)
  cat(s, "\n")
  if (exists("LOG_ACTUAL", envir = .GlobalEnv)) {
    assign("LOG_ACTUAL", c(get("LOG_ACTUAL", envir = .GlobalEnv), s), envir = .GlobalEnv)
  }
  invisible(s)
}
titulo <- function(t) {
  registrar("\n", strrep("=", 78)); registrar(t); registrar(strrep("=", 78))
}
iniciar_log <- function() {
  assign("LOG_ACTUAL", character(0), envir = .GlobalEnv)
  assign("COMPROBACIONES", list(), envir = .GlobalEnv)
}
escribir_log <- function(nombre) {
  writeLines(get("LOG_ACTUAL", envir = .GlobalEnv),
             file.path(RUTAS$logs, paste0("log_", nombre, ".txt")), useBytes = TRUE)
  cp <- get("COMPROBACIONES", envir = .GlobalEnv)
  if (length(cp)) {
    dir.create(file.path(RUTAS$logs, "comprobaciones"), showWarnings = FALSE)
    write.csv(cbind(script = nombre, do.call(rbind, cp)),
              file.path(RUTAS$logs, "comprobaciones", paste0(nombre, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  }
}

# Comprobaciones. Cada script verifica propiedades que deben cumplirse por
# construcción o que son condiciones estadísticas del método, sin importar cuál
# sea el resultado sustantivo:
#   comprobar()  condición que DEBE cumplirse; se marca "pasa" o "revisar".
#   diagnostico() estadístico que se reporta para que el lector lo juzgue
#                (equilibrio entre grupos, varianza identificadora, número de
#                conglomerados); se marca "informativo" y no tiene umbral.
comprobar <- function(nombre, condicion, detalle = "") {
  ok <- isTRUE(condicion)
  fila <- data.frame(comprobacion = nombre, resultado = if (ok) "pasa" else "revisar", detalle = detalle)
  assign("COMPROBACIONES", c(get("COMPROBACIONES", envir = .GlobalEnv), list(fila)), envir = .GlobalEnv)
  registrar(sprintf("  [%s] %s %s", if (ok) "pasa   " else "REVISAR", nombre, detalle))
  invisible(ok)
}
diagnostico <- function(nombre, detalle) {
  fila <- data.frame(comprobacion = nombre, resultado = "informativo", detalle = detalle)
  assign("COMPROBACIONES", c(get("COMPROBACIONES", envir = .GlobalEnv), list(fila)), envir = .GlobalEnv)
  registrar(sprintf("  [diagnóstico] %s %s", nombre, detalle))
}

# TRUE si todas las columnas indicadas tienen coeficiente y error estándar, es
# decir, si ninguna se perdió por colinealidad con los efectos fijos.
sin_alias <- function(m, nombres) all(!is.na(m$coef[nombres])) && all(nombres %in% names(m$se))

# Proporción de la varianza (ponderada) de x que NO explican los efectos fijos:
# es la variación que de verdad identifica el coeficiente.
varianza_residual <- function(x, FE, w) {
  sw <- sqrt(w); r <- qr.resid(qr(FE * sw), x * sw)
  sum(r^2) / sum(((x - sum(w * x) / sum(w)) * sw)^2)
}

# Cada script de resultados guarda una lista con nombre en output/resultados,
# en .rds (para R) y .json (legible por cualquier programa).
guardar_resultado <- function(clave, objeto) {
  saveRDS(objeto, file.path(RUTAS$resultados, paste0(clave, ".rds")))
  jsonlite::write_json(objeto, file.path(RUTAS$resultados, paste0(clave, ".json")),
                       auto_unbox = TRUE, digits = NA, pretty = TRUE, null = "null", na = "null")
}
# guardar_tabla() escribe un data.frame en output/tablas en CSV (UTF-8);
# leer_limpio() lee una base intermedia de data/clean y avisa si falta.
guardar_tabla <- function(df, nombre) {
  write.csv(df, file.path(RUTAS$tablas, paste0(nombre, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
}
leer_limpio <- function(nombre) {
  f <- file.path(RUTAS$clean, paste0(nombre, ".rds"))
  if (!file.exists(f)) stop("Falta ", f, ". Corre antes los scripts de limpieza.")
  readRDS(f)
}
# Lista de registros -> data.frame. Los registros pueden traer columnas
# distintas (por ejemplo, un renglón con una cifra adicional): se rellenan con NA.
filas_a_df <- function(lst) {
  lst <- Filter(Negate(is.null), lst)
  dfs <- lapply(lst, function(x) as.data.frame(x[!vapply(x, function(v) is.list(v) || length(v) != 1, logical(1))],
                                               stringsAsFactors = FALSE))
  cols <- unique(unlist(lapply(dfs, names)))
  do.call(rbind, lapply(dfs, function(d) { for (cc in setdiff(cols, names(d))) d[[cc]] <- NA; d[cols] }))
}

# Pliegues por grupo (validación cruzada): ningún municipio aparece a la vez
# en entrenamiento y en prueba. Los grupos se asignan del más grande al más
# chico al pliegue con menos observaciones, para que los pliegues queden
# balanceados.
pliegues_por_grupo <- function(grupo, k = 5) {
  tam <- sort(table(grupo), decreasing = TRUE)
  carga <- numeric(k); asign <- integer(length(tam)); names(asign) <- names(tam)
  for (g in names(tam)) { j <- which.min(carga); asign[g] <- j; carga[j] <- carga[j] + tam[[g]] }
  unname(asign[as.character(grupo)])
}

# Modelo de triple diferencia del diseño estatal (ver 10_disenio_estatal.R):
# r_des sobre r_ori, dosis, r_ori x dosis (columna "b3") y el bloque de
# efectos fijos, con errores agrupados por entidad. 'extra' agrega columnas de
# control; 'cl' y 'y' cambian el conglomerado y la variable de destino.
ddd_estatal <- function(d, extra = NULL, cl = "p19", y = "r_des") {
  X <- cbind(const = 1, r_ori = d$r_ori, dosis = d$dosis, b3 = d$r_ori * d$dosis, bloque_fijos(d), extra)
  mco_agrupado(d[[y]], X, d$factor, d[[cl]])
}
# Abreviaturas de las 32 entidades, en el orden de su clave del INEGI (1 a 32).
ABREV_ENT <- c("Ags", "BC", "BCS", "Camp", "Coah", "Col", "Chis", "Chih", "CDMX", "Dgo", "Gto", "Gro", "Hgo",
               "Jal", "Méx", "Mich", "Mor", "Nay", "NL", "Oax", "Pue", "Qro", "QR", "SLP", "Sin", "Son", "Tab",
               "Tamps", "Tlax", "Ver", "Yuc", "Zac")
# Desviación estándar de la intensidad entre las entidades de la muestra (una
# observación por entidad). Es la escala en que se reportan los coeficientes
# del diseño estatal: "efecto de una d.e. de intensidad".
escala_intensidad <- function(d) sd(tapply(d$intens, d$p19, function(x) x[1]))

# Quita acentos y deja solo letras minúsculas, para empatar nombres de entidad.
normalizar_nombre <- function(x) gsub("[^a-z]", "", tolower(chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunAEIOUUN", x)))

# Detiene un módulo que necesita la población municipal de CONAPO si no está.
exigir_poblacion_municipal <- function() {
  if (!file.exists(file.path(RUTAS$clean, "pob_municipal_anual.rds")))
    stop("Falta la población municipal de CONAPO 1990-2040. Ver INSTRUCCIONES_DATOS.md")
}

# 2. Indicadoras y efectos fijos ----
# Una columna 0/1 por categoría, omitiendo la primera (categoría de
# referencia). Con 'niveles' se crean todas las categorías aunque alguna no
# aparezca en la submuestra; con 'quitar' se omite una categoría elegida.
dummies <- function(x, prefijo, niveles = NULL, quitar_primero = TRUE, quitar = NULL) {
  if (is.null(niveles)) niveles <- sort(unique(x[!is.na(x)]))
  niveles_col <- if (quitar_primero) niveles[-1] else niveles
  if (!is.null(quitar)) niveles_col <- setdiff(niveles_col, quitar)
  m <- vapply(niveles_col, function(l) as.numeric(!is.na(x) & x == l), numeric(length(x)))
  if (is.null(dim(m))) m <- matrix(m, nrow = length(x))
  colnames(m) <- paste0(prefijo, niveles_col)
  m
}

# Bloque de controles de la triple diferencia:
#   * efectos fijos de entidad de residencia a los 14 años (e_) y de año de
#     nacimiento (c_);
#   * sus interacciones con el rango de origen (ri_, rc_), que permiten que la
#     pendiente rango-rango difiera de manera permanente entre entidades y que
#     cambie entre generaciones por razones ajenas a la violencia;
#   * opcionalmente, indicadoras de tamaño de localidad a los 14 años y su
#     interacción con el rango (diseño municipal).
bloque_fijos <- function(d, con_rango = TRUE, tams = NULL) {
  E <- dummies(as.integer(d$p19), "e_")
  C <- dummies(as.integer(d$nac), "c_")
  piezas <- list(E, C)
  if (con_rango) {
    ri <- E * d$r_ori; colnames(ri) <- paste0("ri_", colnames(E))
    rc <- C * d$r_ori; colnames(rc) <- paste0("rc_", colnames(C))
    piezas <- c(piezas, list(ri, rc))
  }
  for (cc in tams) {
    x <- cbind(d[[cc]], d[[cc]] * d$r_ori)
    colnames(x) <- c(paste0("x_", cc), paste0("xr_", cc))
    piezas <- c(piezas, list(x))
  }
  do.call(cbind, piezas)
}

# Agrega a d las indicadoras de tamaño de localidad a los 14 años (categoría
# de referencia: la primera) y devuelve sus nombres.
agregar_tamanos <- function(d) {
  td <- dummies(d$tam, "t_")
  for (cc in colnames(td)) d[[cc]] <- td[, cc]
  attr(d, "tams") <- colnames(td)
  d
}

# 3. MCO ponderados con errores agrupados ----
# Estima y = X b por mínimos cuadrados ponderados con el factor de expansión
# de la encuesta y calcula la matriz de varianzas robusta a correlación dentro
# de conglomerados (Liang y Zeger), con la corrección de muestra finita
# habitual (CR1, la misma de Stata):
#   V = G/(G-1) * (N-1)/(N-K) * (X'WX)^-1 [sum_g X_g'W_g e_g e_g'W_g X_g] (X'WX)^-1
# donde G es el número de conglomerados, N las observaciones y K las columnas
# de X. Las pruebas individuales usan la distribución normal y las conjuntas
# una F con G - 1 grados de libertad en el denominador, lo prudente cuando hay
# pocos conglomerados (31 entidades).
# X debe incluir la constante. Columnas redundantes quedan con coeficiente NA.
# quitar_constantes = TRUE elimina columnas sin variación en la submuestra
# (por ejemplo, un año de nacimiento que no aparece en un subgrupo).
mco_agrupado <- function(y, X, w, cl, quitar_constantes = FALSE) {
  ok <- !is.na(y) & stats::complete.cases(X) & !is.na(w) & !is.na(cl)
  y <- y[ok]; X <- X[ok, , drop = FALSE]; w <- w[ok]; cl <- cl[ok]
  if (quitar_constantes) {
    v <- apply(X, 2, sd)
    X <- X[, v > 0 | colnames(X) == "const", drop = FALSE]
  }
  K <- ncol(X); N <- nrow(X); sw <- sqrt(w)
  b_todos <- qr.coef(qr(X * sw), y * sw)
  vivo <- !is.na(b_todos)
  Xv <- X[, vivo, drop = FALSE]; b <- b_todos[vivo]
  e <- as.vector(y - Xv %*% b)
  Ainv <- solve(crossprod(Xv * sw))
  S <- rowsum(Xv * (w * e), cl, reorder = FALSE)
  G <- nrow(S)
  V <- Ainv %*% crossprod(S) %*% Ainv * (G / (G - 1)) * ((N - 1) / (N - K))
  coef <- setNames(rep(NA_real_, K), colnames(X)); coef[vivo] <- b
  dimnames(V) <- list(colnames(Xv), colnames(Xv))
  list(coef = coef, V = V, se = setNames(sqrt(diag(V)), colnames(Xv)),
       n = N, G = G, K = K, resid = e, ajustados = as.vector(Xv %*% b))
}

# Combinación lineal de coeficientes r'b, con su error estándar y valor p.
# Ejemplo: el efecto sobre el rango esperado de quien nace en el percentil 25
# es b(dosis) + 0.25 b(rango x dosis).
comb_lineal <- function(m, r) {
  nm <- names(r)
  est <- sum(m$coef[nm] * r)
  se <- sqrt(as.numeric(t(r) %*% m$V[nm, nm, drop = FALSE] %*% r))
  list(est = est, se = se, p = pval_normal(est, se))
}

# Prueba de Wald de que un conjunto de coeficientes es cero, con F(q, G - 1).
prueba_F <- function(m, nombres) {
  nombres <- nombres[nombres %in% names(m$se)]
  b <- m$coef[nombres]; V <- m$V[nombres, nombres, drop = FALSE]; q <- length(nombres)
  Fv <- as.numeric(t(b) %*% solve(V) %*% b) / q
  list(F = Fv, p = pf(Fv, q, m$G - 1, lower.tail = FALSE), q = q)
}

# MCO ponderado sin inferencia (para residuos y valores ajustados).
mco_simple <- function(y, X, w) {
  sw <- sqrt(w); b <- qr.coef(qr(X * sw), y * sw); b[is.na(b)] <- 0
  list(coef = b, ajustados = as.vector(X %*% b))
}

# Pendiente rango-rango: regresión ponderada del rango de destino sobre el de
# origen, sin controles. Es la medida de persistencia intergeneracional.
pendiente <- function(x, y, w) unname(coef(lm.wfit(cbind(1, x), y, w))[2])

# 4. Medición ----
# Rango percentil ponderado dentro de cada grupo (cohorte de nacimiento del
# CEEY): cada persona recibe la proporción de la población, ponderada por el
# factor de expansión, que queda por debajo de ella más la mitad de su propio
# peso, [suma acumulada(w) - w/2] / suma(w). Así el rango es comparable entre
# generaciones que vivieron con niveles de activos muy distintos.
# Los empates (hogares con exactamente los mismos activos, personas con los
# mismos años de escolaridad) se ordenan según el orden de las filas de la
# encuesta, de modo que el resultado es reproducible.
rango_ponderado <- function(x, w, by) {
  o <- rep(NA_real_, length(x))
  ok <- !is.na(x) & !is.na(by)
  for (g in unique(by[ok])) {
    i <- which(ok & by == g)
    s <- i[order(x[i])]
    ws <- w[s]
    o[s] <- (cumsum(ws) - 0.5 * ws) / sum(ws)
  }
  o
}

# Índice de recursos del hogar: primer componente principal de reactivos
# dicotómicos de servicios, vivienda, bienes y activos (1 = el hogar lo tenía),
# más reactivos numéricos (número de cuartos). Las respuestas "no sabe" (8) y
# "no contesta" (9) se imputan con la media del reactivo; cada reactivo se
# estandariza antes de extraer el componente. El signo se orienta para que
# valores altos signifiquen más recursos. Devuelve también la proporción de la
# varianza que explica el componente.
indice_pca <- function(datos, columnas, numericas = NULL) {
  X <- sapply(columnas, function(cc) {
    v <- suppressWarnings(as.numeric(datos[[cc]]))
    x <- as.numeric(!is.na(v) & v == 1)
    x[!is.na(v) & v %in% c(8, 9)] <- NA
    x
  })
  for (cc in numericas) {
    v <- suppressWarnings(as.numeric(datos[[cc]]))
    v[!is.na(v) & v > 20] <- NA                       # valores implausibles
    X <- cbind(X, (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE))
    colnames(X)[ncol(X)] <- cc
  }
  mu <- colMeans(X, na.rm = TRUE)
  for (j in seq_len(ncol(X))) X[is.na(X[, j]), j] <- mu[j]
  s <- apply(X, 2, sd); s[s == 0] <- 1
  X <- sweep(sweep(X, 2, colMeans(X)), 2, s, "/")
  Mc <- sweep(X, 2, colMeans(X))
  sv <- svd(Mc, nu = 0, nv = 1)
  comp <- as.vector(Mc %*% sv$v[, 1])
  if (cor(comp, rowMeans(X)) < 0) comp <- -comp
  list(indice = comp, varianza = sv$d[1]^2 / sum(sv$d^2))
}

# Componente de cohorte de la dosis: fracción de la ventana de edades
# [a0, a1] (por omisión, de 10 a 18 años) que cayó entre 'desde' y 'hasta'.
# Con desde = 2007: 0 para nacidos antes de 1989, 1 para nacidos desde 1997.
fraccion_ventana <- function(nac, a0 = 10, a1 = 18, desde = 2007, hasta = Inf) {
  sapply(nac, function(n) { y <- (n + a0):(n + a1); sum(y >= desde & y <= hasta) / length(y) })
}

# Grupos de año de nacimiento del estudio de eventos. La referencia es el
# grupo 1979-82; los grupos cuya ventana formativa cerró antes de 2007 (dosis
# cero) sirven para probar tendencias previas.
CORTES_GRP <- c(1958, 1970, 1974, 1978, 1982, 1986, 1990, 1994, 1998)
ETIQ_GRP <- c("<=1970", "1971-74", "1975-78", "1979-82", "1983-86", "1987-90", "1991-94", "1995-98")
grupo_nac <- function(nac) as.character(cut(nac, breaks = CORTES_GRP, labels = paste0("g", 0:7), right = TRUE))

# Medida municipal "dentro de la entidad": se estandariza en la muestra y se le
# resta la media de la entidad de origen. Así la comparación es entre
# municipios del mismo estado y cualquier rasgo estatal queda fuera.
intraestatal <- function(x, ent) {
  z <- (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
  z - ave(z, ent, FUN = function(v) mean(v, na.rm = TRUE))
}

# Corrección de Holm (1979) por pruebas múltiples: controla la probabilidad de
# cometer al menos un falso positivo en un conjunto de pruebas.
holm <- function(p) p.adjust(p, method = "holm")

# Índice de Rand ajustado (Hubert y Arabie, 1985): acuerdo entre dos
# particiones; 1 = idénticas, 0 = lo esperado por azar.
rand_ajustado <- function(a, b) {
  tab <- table(a, b); n <- sum(tab)
  sc <- sum(choose(tab, 2)); sa <- sum(choose(rowSums(tab), 2)); sb <- sum(choose(colSums(tab), 2))
  esp <- sa * sb / choose(n, 2); mx <- (sa + sb) / 2
  if (mx == esp) return(1)
  (sc - esp) / (mx - esp)
}

# Umbral de Benjamini y Hochberg (1995): el mayor valor p que sigue siendo
# significativo cuando se controla la tasa de falsos descubrimientos.
umbral_fdr <- function(p, alpha = 0.05) {
  n <- length(p); ps <- sort(p, decreasing = TRUE); s <- which(ps < (n:1) * alpha / n)
  if (length(s) == 0) alpha / n else ps[s[1]]
}

# Tasas suavizadas por Bayes empírico global (Marshall, 1991): la tasa de un
# municipio pequeño se acerca a la media nacional en proporción a su ruido.
# Evita que un municipio de 2 000 habitantes con un homicidio aparezca como el
# más violento del país.
bayes_empirico <- function(e, p) {
  ok <- !is.na(e) & !is.na(p)
  r <- e / p; m <- sum(e[ok]) / sum(p[ok])
  s2 <- max(sum(p[ok] * (r[ok] - m)^2) / sum(p[ok]) - m / mean(p[ok]), 0)
  w <- s2 / (s2 + m / p)
  w * r + (1 - w) * m
}

# 5. Permutación y estudio de eventos ----
# Prueba de aleatorización (Young, 2019). Con 31 entidades los errores
# agrupados tienden a rechazar de más. La alternativa es reasignar al azar la
# intensidad de violencia entre entidades (conservando el calendario de cada
# cohorte), reestimar b3 miles de veces y ver qué tan extremo es el valor
# observado. Para hacerlo rápido se usa el teorema de Frisch-Waugh-Lovell: los
# efectos fijos se eliminan una sola vez y cada permutación solo recalcula las
# dos columnas que cambian. Devuelve el valor p de b3 y, si se pide, el del
# efecto en el percentil p_efecto (b2 + p b3).
permutar_intensidad <- function(d, n_perm = N_PERM, semilla = SEMILLA, p_efecto = NULL, intens_col = "intens") {
  ents <- sort(unique(d$p19))
  sw <- sqrt(d$factor)
  q <- qr(cbind(1, d$r_ori, bloque_fijos(d)) * sw)
  res <- function(v) qr.resid(q, v * sw)
  ry <- res(d$r_des)
  pos <- match(d$p19, ents)
  iv <- d[[intens_col]][match(ents, d$p19)]
  coefs <- function(vec) {
    dos <- vec[pos] * d$frac
    b <- qr.coef(qr(cbind(res(dos), res(d$r_ori * dos))), ry)
    c(b3 = b[2], efecto = if (is.null(p_efecto)) NA else b[1] + p_efecto * b[2])
  }
  real <- coefs(iv)
  set.seed(semilla)
  nulo <- t(replicate(n_perm, coefs(sample(iv))))
  list(real = real, nulo = nulo,
       p = mean(abs(nulo[, 1]) >= abs(real[1]) - 1e-12),
       p_efecto = if (is.null(p_efecto)) NA else mean(abs(nulo[, 2]) >= abs(real[2]) - 1e-12),
       q = quantile(nulo[, 1], c(0.025, 0.975), type = 7))
}

# Estudio de eventos: sustituye la dosis por la interacción del rango de
# origen con la medida de violencia en cada grupo de nacimiento. Los grupos
# cuya ventana formativa cerró antes de 2007 no pudieron ser afectados: si sus
# coeficientes son distintos de cero hay una tendencia previa diferencial y el
# supuesto de identificación no se sostiene. Lleva los mismos efectos fijos que
# el modelo principal, incluida la pendiente por año de nacimiento; sin ella, la
# tendencia generacional de la persistencia contamina los coeficientes previos.
estudio_eventos <- function(d, intens_col = "intens", cl = "p19", tams = NULL, escala_k) {
  d$grp <- grupo_nac(d$nac)
  Gm <- dummies(d$grp, "g_", niveles = paste0("g", 0:7), quitar_primero = FALSE, quitar = "g3")
  I <- d[[intens_col]]
  dd <- Gm * I; colnames(dd) <- paste0("d_", colnames(Gm))
  ev <- Gm * (d$r_ori * I); colnames(ev) <- paste0("ev_", colnames(Gm))
  X <- cbind(const = 1, r_ori = d$r_ori, dd, ev, bloque_fijos(d, tams = tams))
  m <- mco_agrupado(d$r_des, X, d$factor, d[[cl]])
  dosis <- I * d$frac
  prev <- setdiff(paste0("g", 0:7)[sapply(paste0("g", 0:7), function(g) all(dosis[d$grp == g] == 0))], "g3")
  f <- prueba_F(m, paste0("ev_g_", prev))
  coef <- lapply(0:7, function(i) {
    g <- paste0("g", i)
    if (g == "g3") return(list(grupo = ETIQ_GRP[i + 1], b = 0, se = 0, t = NA_real_, previo = FALSE, ref = TRUE))
    nm <- paste0("ev_g_", g)
    list(grupo = ETIQ_GRP[i + 1], b = m$coef[[nm]] * escala_k, se = m$se[[nm]] * escala_k,
         t = m$coef[[nm]] / m$se[[nm]], previo = g %in% prev, ref = FALSE)
  })
  list(coef = coef, grupos_previos = ETIQ_GRP[match(prev, paste0("g", 0:7))], F = f$F, p = f$p,
       referencia = "1979-82")
}

# 6. Lectura de defunciones ----
# Lee las variables pedidas de un archivo DBF de las estadísticas de
# defunciones del INEGI y las devuelve como números (NA si el campo no es un
# número entero). El archivo se lee como bytes y solo se decodifican los
# campos necesarios, lo que permite procesar 31 años de microdatos (1.9 GB) en
# pocos minutos y sin cargar tablas enormes en memoria. Los registros marcados
# como borrados en el archivo se descartan. También devuelve cuántos dígitos
# tenía cada valor, porque el año de ocurrencia viene con dos dígitos hasta
# 1997 y con cuatro desde 1998.
leer_dbf_enteros <- function(archivo, campos) {
  b <- readBin(archivo, "raw", n = file.size(archivo))
  le <- function(i, n) sum(as.integer(b[i:(i + n - 1)]) * 256^(0:(n - 1)))
  nrec <- le(5, 4); hl <- le(9, 2); rl <- le(11, 2)
  fl <- list(); off <- 1; i <- 33
  while (b[i] != as.raw(0x0D)) {
    nb <- b[i:(i + 10)]; nb <- nb[seq_len(which(c(nb, as.raw(0)) == as.raw(0))[1] - 1)]
    lon <- as.integer(b[i + 16])
    fl[[toupper(rawToChar(nb))]] <- c(off, lon); off <- off + lon; i <- i + 32
  }
  R <- matrix(b[(hl + 1):(hl + nrec * rl)], nrow = rl)
  rm(b)
  vivo <- R[1, ] != as.raw(0x2A)                     # '*' = registro borrado
  out <- list(n_registros = sum(vivo))
  for (cc in campos) {
    if (is.null(fl[[cc]])) stop("El archivo ", basename(archivo), " no tiene el campo ", cc)
    o <- fl[[cc]][1] + 1; l <- fl[[cc]][2]
    D <- matrix(as.integer(R[o:(o + l - 1), vivo, drop = FALSE]), nrow = l)
    dig <- D >= 48 & D <= 57
    val <- numeric(ncol(D))
    for (k in seq_len(l)) val <- ifelse(dig[k, ], val * 10 + D[k, ] - 48, val)
    ndig <- colSums(dig)
    valido <- ndig > 0 & colSums(!(dig | D == 32)) == 0
    val[!valido] <- NA
    out[[cc]] <- val
    out[[paste0(cc, "_digitos")]] <- ndig
  }
  out
}
