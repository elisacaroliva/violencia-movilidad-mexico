# 17_espacial.R — estadística espacial municipal y violencia de los vecinos
#
# Propósito
#   Describir dónde se concentraron la violencia y la movilidad, y probar si
#   la comparación municipal está contaminada por la violencia de los
#   municipios vecinos.
#   * Mapa de 2 469 municipios (marco 2020); contigüidad tipo reina
#     estandarizada por renglón; los municipios sin vecinos (islas) se unen a
#     su vecino más cercano.
#   * Violencia: log(1 + tasa) con Bayes empírico. Moran global (también
#     dentro del estado) y LISA univariado (Anselin, 1995) con 999
#     permutaciones y corrección por tasa de falsos descubrimientos.
#   * Movilidad por municipio de origen: cuántos puntos de rango por encima o
#     por debajo quedan sus nacidos respecto de lo que predice su origen y su
#     generación, encogido hacia cero según el número de encuestados; solo
#     municipios con al menos 5 encuestados, con sus 6 vecinos con datos más
#     cercanos.
#   * LISA bivariado: la movilidad de cada municipio contra la violencia de
#     sus vecinos, con permutación condicional.
#   * Derrames: el diseño municipal con la violencia propia y la de los
#     vecinos. Si la de los vecinos importara, los municipios de comparación
#     también estarían tratados.
#   * Índice municipal de cuatro delitos: Moran, LISA y triple diferencia.
#   * Riqueza del hogar de origen y del hogar actual por municipio de origen.
#
# Correspondencia con el artículo: cuadro 7 (Moran y LISA); cuadro 3,
# renglón 9 (derrames, sección I); cuadro 2, renglón 6 (sección L). El mapa con todas las medidas se escribe
# en output/tablas/espacial_municipios.gpkg y lo usa 23_figuras.R.
# Salida: output/resultados/espacial.rds (claves 'espacial', 'espacial2' para
# el índice de cuatro delitos y la riqueza, y 'delitos_separados').

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("17. ESTADÍSTICA ESPACIAL MUNICIPAL")
for (p in c("sf", "spdep")) if (!requireNamespace(p, quietly = TRUE)) stop("Instala el paquete '", p, "'")
suppressPackageStartupMessages({ library(sf); library(spdep) })
set.seed(SEMILLA)

# A. Mapa y vecindad ----
# Contigüidad tipo reina: dos municipios son vecinos si comparten al menos un
# punto de su frontera. Los pesos se estandarizan por renglón, de modo que el
# "rezago espacial" de un municipio es el promedio de sus vecinos.
# El mapa con las tasas ya calculadas sale de 05_insumos_municipales.R.
G <- leer_limpio("mapa_municipios")
N <- nrow(G)
nb <- spdep::poly2nb(G, queen = TRUE)
islas <- which(spdep::card(nb) == 0)
if (length(islas)) {
  cen <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(G)))
  for (i in islas) {
    d <- sqrt((cen[, 1] - cen[i, 1])^2 + (cen[, 2] - cen[i, 2])^2); d[i] <- Inf
    j <- which.min(d)
    nb[[i]] <- as.integer(j)
    nb[[j]] <- sort(unique(c(setdiff(nb[[j]], 0L), as.integer(i))))
  }
}
Wq <- spdep::nb2listw(nb, style = "W", zero.policy = TRUE)
comprobar("Matriz de vecindad estandarizada por renglón (cada renglón suma 1)",
          all(abs(sapply(Wq$weights, sum) - 1) < 1e-10))
comprobar("Ningún municipio queda sin vecinos", all(spdep::card(nb) > 0))
vec <- lapply(seq_len(N), function(i) nb[[i]])
registrar(sprintf("  Municipios: %d; vecinos (reina): mediana %d, máximo %d; islas unidas: %d",
                  N, median(spdep::card(nb)), max(spdep::card(nb)), length(islas)))

# B. Funciones de Moran y LISA ----
# Medidas de violencia del mapa (construidas en 05_insumos_municipales.R):
# v_nivel: log(1 + tasa 2007-2017 suavizada); v_pre: lo mismo para 1990-2006;
# v_aumento: la diferencia. Las versiones "crudas" (sin suavizar) entran en la
# prueba de derrames, igual que en el diseño municipal.
# demean() resta la media de la entidad: con ella, Moran mide la agrupación
# dentro de los estados y no la que se debe a diferencias entre estados.
demean <- function(x, ent) x - ave(x, ent)

# moran(): I de Moran global con su valor p de permutación; agrega el
# resultado a la lista 'dest'.
moran <- function(x, w, etq, dest) {
  m <- spdep::moran.mc(as.numeric(x), w, nsim = N_PERM_ESP, zero.policy = TRUE)
  nul <- m$res[seq_len(N_PERM_ESP)]
  # z de permutación: distancia del I observado al centro de su distribución
  # bajo reasignaciones al azar, en desviaciones estándar de esa distribución.
  z <- (unname(m$statistic) - mean(nul)) / sd(nul)
  dest[[etq]] <- list(I = unname(m$statistic), esperado = -1 / (length(x) - 1), z = z, p = m$p.value)
  registrar(sprintf("  %-58s I = %+.3f   z = %6.2f   p = %.3f", etq, m$statistic, z, m$p.value))
  dest
}
# Cuadrante de cada municipio según su valor (z) y el de sus vecinos (lag):
# 1 = alto-alto, 2 = bajo-alto, 3 = bajo-bajo, 4 = alto-bajo.
cuadrante <- function(z, lag) ifelse(z > 0 & lag > 0, 1, ifelse(z < 0 & lag > 0, 2, ifelse(z < 0 & lag < 0, 3, ifelse(z > 0 & lag < 0, 4, 0))))
# lisa(): Moran local (LISA) con valores p de permutación condicional. Cuenta
# los municipios significativos de cada cuadrante con p < 0.05 y con el
# umbral de Benjamini-Hochberg (FDR). Devuelve el cuadrante de cada
# municipio, 0 si no es significativo.
lisa <- function(x, w, etq) {
  x <- as.numeric(x)
  L <- spdep::localmoran_perm(x, w, nsim = N_PERM_ESP, zero.policy = TRUE, iseed = SEMILLA)
  col_p <- grep("folded", colnames(L))
  if (!length(col_p)) col_p <- grep("Sim", colnames(L))
  p <- L[, col_p[1]]
  z <- x - mean(x); q <- cuadrante(z, spdep::lag.listw(w, z, zero.policy = TRUE))
  u <- umbral_fdr(p)
  nm <- c(`1` = "HH", `3` = "LL", `2` = "LH", `4` = "HL")
  cuenta <- lapply(nm, function(k) sum(q == as.numeric(names(nm)[nm == k]) & p < 0.05)); names(cuenta) <- nm
  cfdr <- lapply(nm, function(k) sum(q == as.numeric(names(nm)[nm == k]) & p <= u)); names(cfdr) <- nm
  registrar(sprintf("  %-44s %s | FDR: %s", etq, paste(names(cuenta), unlist(cuenta), collapse = "  "),
                    paste(names(cfdr), unlist(cfdr), collapse = "  ")))
  list(q = ifelse(p < 0.05, q, 0), p = p, res = list(cuenta = cuenta, cuenta_fdr = cfdr))
}

# Bajo la hipótesis nula de aleatoriedad espacial, el promedio de las
# permutaciones debe estar cerca del valor esperado de Moran, -1/(n-1).
nulo_moran <- spdep::moran.mc(G$v_nivel, Wq, nsim = N_PERM_ESP, zero.policy = TRUE)$res[1:N_PERM_ESP]
comprobar("La distribución de permutación de Moran está centrada en su valor esperado -1/(n-1)",
          abs(mean(nulo_moran) + 1 / (N - 1)) < 3 * sd(nulo_moran) / sqrt(N_PERM_ESP),
          sprintf("(media %.4f, esperado %.4f)", mean(nulo_moran), -1 / (N - 1)))

# C. Moran global de la violencia ----
MORAN <- list(); LISA <- list()
titulo("C. MORAN GLOBAL DE LA VIOLENCIA")
MORAN <- moran(G$v_nivel, Wq, "Violencia, nivel 2007-17", MORAN)
MORAN <- moran(G$v_pre, Wq, "Violencia, nivel 1990-2006", MORAN)
MORAN <- moran(G$v_aumento, Wq, "Violencia, aumento sobre 1990-2006", MORAN)
# Moran de la tasa con el ajuste de Bayes empírico de Assunção y Reis (1999),
# que corrige la varianza desigual de las tasas de municipios chicos.
okp <- !is.na(G$p_post)
mr <- spdep::EBImoran.mc(n = G$e_post[okp], x = G$p_post[okp], listw = if (all(okp)) Wq else subset(Wq, okp, zero.policy = TRUE),
                         nsim = N_PERM_ESP, zero.policy = TRUE)
nul_ar <- mr$res[seq_len(N_PERM_ESP)]
MORAN[["Violencia, tasa 2007-17 (Assunção-Reis)"]] <- list(I = unname(mr$statistic), z = (unname(mr$statistic) - mean(nul_ar)) / sd(nul_ar),
                                                          p = mr$p.value)
registrar(sprintf("  %-58s I = %+.3f   p = %.3f", "Violencia, tasa 2007-17 (Assunção-Reis)", mr$statistic, mr$p.value))
MORAN <- moran(demean(G$v_nivel, G$ent), Wq, "Violencia, nivel 2007-17, dentro del estado", MORAN)
MORAN <- moran(demean(G$v_aumento, G$ent), Wq, "Violencia, aumento, dentro del estado", MORAN)

# D. LISA univariado de la violencia ----
titulo("D. LISA UNIVARIADO DE LA VIOLENCIA")
for (z in list(c("v_nivel", "Violencia, nivel 2007-17"), c("v_aumento", "Violencia, aumento"))) {
  l <- lisa(G[[z[1]]], Wq, z[2]); G[[paste0("q_", z[1])]] <- l$q; LISA[[z[2]]] <- l$res
}

# E. Movilidad por municipio de origen ----
# Las secciones E a I usan la encuesta (ESRU-EMOVI). Sin ella, el script hace
# sólo la estadística espacial de la violencia (A-D y la parte de J que no usa
# la movilidad) y escribe el mapa con esas medidas.
Tm <- NULL; en <- NULL; idx_S <- integer(0); BIV <- list(); PERFIL <- list(); DERR <- list(); Mm <- NULL
if (HAY_EMOVI) {
titulo("E. MOVILIDAD POR MUNICIPIO DE ORIGEN")
# Movilidad relativa: residuo de cada persona respecto del rango de destino
# que predicen su rango de origen y su año de nacimiento (con pendiente por
# año), en puntos de rango. La movilidad del municipio es la media ponderada
# de esos residuos, encogida hacia cero según su fiabilidad: encoger() aplica
# Bayes empírico con lambda = tau2 / (tau2 + s2 / n), donde tau2 es la
# varianza real entre municipios y s2 la mediana de las varianzas dentro de
# los municipios. 'sube' es el rango esperado de
# quienes vienen de la mitad baja (origen < 0.5), encogido hacia su media.
df <- leer_limpio("emovi_construida")
df$mun <- suppressWarnings(as.numeric(df$p20_COD))
P <- df[!is.na(df$mun) & df$mun >= 1001 & df$mun <= 32999 & df$mun %in% G$cvemun, ]
C <- dummies(as.integer(P$nac), "c_"); rc <- C * P$r_ori
X <- cbind(1, P$r_ori, C, rc)
P$resid <- (P$r_des - mco_simple(P$r_des, X, P$factor)$ajustados) * 100
P$sube <- P$r_des * 100
por_municipio <- function(d, col) {
  sp <- split(d, d$mun)
  data.frame(mun = as.numeric(names(sp)), n = sapply(sp, nrow),
             media = sapply(sp, function(x) sum(x[[col]] * x$factor) / sum(x$factor)),
             var = sapply(sp, function(x) if (nrow(x) > 1) var(x[[col]]) else NA_real_))
}
encoger <- function(t, centro) {
  s2 <- median(t$var, na.rm = TRUE); ruido <- s2 / t$n
  tau2 <- max(var(t$media) - mean(ruido), 1e-9); lam <- tau2 / (tau2 + ruido)
  list(est = centro + lam * (t$media - centro), lam = lam, tau2 = tau2, s2 = s2)
}
Tm <- por_municipio(P, "resid"); en <- encoger(Tm, 0); Tm$mov <- en$est; Tm$fiab <- en$lam
ab <- P[P$r_ori < 0.5, ]; Ta <- por_municipio(ab, "sube")
Ta$sube <- encoger(Ta, sum(ab$sube * ab$factor) / sum(ab$factor))$est
Tm$sube <- Ta$sube[match(Tm$mun, Ta$mun)]
G$n <- Tm$n[match(G$cvemun, Tm$mun)]; G$mov <- Tm$mov[match(G$cvemun, Tm$mun)]; G$sube <- Tm$sube[match(G$cvemun, Tm$mun)]
# Cambio entre generaciones dentro del municipio: movilidad relativa de quienes
# tuvieron alguna parte de su ventana formativa después de 2007 menos la de
# quienes no, con al menos 3 personas en cada grupo. La diferencia se encoge
# hacia cero según su ruido (el de las dos medias), igual que la movilidad.
ex <- por_municipio(P[P$frac > 0, ], "resid"); no <- por_municipio(P[P$frac == 0, ], "resid")
cam <- merge(ex, no, by = "mun", suffixes = c("_1", "_0"))
cam_todos <- cam
cam <- cam[cam$n_1 >= 3 & cam$n_0 >= 3, ]
ruido_c <- en$s2 * (1 / cam$n_1 + 1 / cam$n_0); dif <- cam$media_1 - cam$media_0
tau2_c <- max(var(dif) - mean(ruido_c), 1e-9)
cam$cambio <- tau2_c / (tau2_c + ruido_c) * dif
G$cambio <- cam$cambio[match(G$cvemun, cam$mun)]
G$con_mov <- !is.na(G$n) & G$n >= MIN_N_MOV
registrar(sprintf("  %s personas en %d municipios; tau %.1f, ruido %.1f; fiabilidad media (n >= %d) %.2f",
                  format(nrow(P), big.mark = ","), nrow(Tm), sqrt(en$tau2), sqrt(en$s2), MIN_N_MOV,
                  mean(Tm$fiab[Tm$n >= MIN_N_MOV])))

# F. Moran y LISA de la movilidad ----
# Solo municipios con al menos MIN_N_MOV encuestados. Como muchos de ellos no
# son contiguos entre sí, la vecindad son los seis municipios con datos más
# cercanos (knn_w).
idx_S <- which(G$con_mov); S <- G[idx_S, ]
knn_w <- function(sfobj) {
  co <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(sfobj)))
  spdep::nb2listw(spdep::knn2nb(spdep::knearneigh(co, k = 6)), style = "W")
}
Wk <- knn_w(S)
MORAN <- moran(S$mov, Wk, "Movilidad relativa del municipio", MORAN)
Sb <- S[!is.na(S$sube), ]; MORAN <- moran(Sb$sube, knn_w(Sb), "Rango esperado de quien viene de la mitad baja", MORAN)
MORAN <- moran(demean(S$mov, S$ent), Wk, "Movilidad relativa, dentro del estado", MORAN)
S10 <- G[!is.na(G$n) & G$n >= 10, ]; MORAN <- moran(S10$mov, knn_w(S10), "Movilidad relativa, sólo municipios con n >= 10", MORAN)
l <- lisa(S$mov, Wk, "Movilidad relativa"); G$q_mov <- NA; G$q_mov[idx_S] <- l$q; LISA[["Movilidad relativa"]] <- l$res

# G. LISA bivariado ----
# Relaciona la movilidad de cada municipio con la violencia promedio de sus
# vecinos (contigüidad reina sobre los 2 469 municipios). La permutación es
# condicional: se fija el valor del municipio y se sortean sus vecinos.
titulo("G. LISA BIVARIADO: MOVILIDAD CONTRA VIOLENCIA DE LOS VECINOS")
biv_global_p <- function(zx, lag) {
  Ig <- mean(zx * lag); nul <- replicate(N_PERM_ESP, mean(sample(zx) * lag))
  list(I = Ig, p = min((min(sum(nul >= Ig), sum(nul <= Ig)) + 1) / (N_PERM_ESP + 1) * 2, 1))
}
bivariado <- function(x_S, idx_S, y_todo, etq) {
  zx <- zscore_pob(x_S); zy <- zscore_pob(y_todo)
  lag <- sapply(idx_S, function(i) mean(zy[vec[[i]]]))
  I <- zx * lag; p <- numeric(length(idx_S))
  for (j in seq_along(idx_S)) {
    i <- idx_S[j]; k <- length(vec[[i]]); pool <- zy[-i]
    sims <- replicate(N_PERM_ESP, mean(pool[sample.int(length(pool), k)])) * zx[j]
    mayor <- sum(sims >= I[j]); p[j] <- (min(mayor, N_PERM_ESP - mayor) + 1) / (N_PERM_ESP + 1)
  }
  q <- cuadrante(zx, lag); qs <- ifelse(p < 0.05, q, 0); u <- umbral_fdr(p)
  nm <- c(HH = 1, LL = 3, LH = 2, HL = 4)
  g <- biv_global_p(zx, lag)
  r <- list(I_global = g$I, p_global = g$p, cuenta = as.list(sapply(nm, function(v) sum(qs == v))),
            cuenta_fdr = as.list(sapply(nm, function(v) sum(q == v & p <= u))),
            corr_propia = cor(x_S, y_todo[idx_S]), corr_vecinos = cor(zx, lag))
  registrar(sprintf("  %-46s I global = %+.3f (p = %.3f)  %s", etq, g$I, g$p,
                    paste(names(r$cuenta), unlist(r$cuenta), collapse = "  ")))
  list(qs = qs, res = r)
}
BIV <- list()
for (z in list(c("v_nivel", "Movilidad vs. violencia vecina, nivel"), c("v_aumento", "Movilidad vs. violencia vecina, aumento"))) {
  b <- bivariado(S$mov, idx_S, G[[z[1]]], z[2]); G[[paste0("qb_", z[1])]] <- NA; G[[paste0("qb_", z[1])]][idx_S] <- b$qs
  BIV[[z[2]]] <- b$res
}
mov_dm <- demean(S$mov, S$ent)
for (z in list(c("v_nivel", "dentro del estado, nivel"), c("v_aumento", "dentro del estado, aumento"))) {
  zy <- zscore_pob(demean(G[[z[1]]], G$ent)); lag <- sapply(idx_S, function(i) mean(zy[vec[[i]]]))
  g <- biv_global_p(zscore_pob(mov_dm), lag); BIV[[z[2]]] <- list(I_global = g$I, p_global = g$p)
  registrar(sprintf("  %-46s I global = %+.3f (p = %.3f)", z[2], g$I, g$p))
}
# Cambio de movilidad entre generaciones contra el aumento de la violencia de
# los vecinos: es la versión espacial más cercana a la pregunta del artículo
# (¿cambió la movilidad donde la violencia subió alrededor?).
biv_global <- function(x, y_todo, ids) {
  zx <- zscore(x); zy <- zscore(y_todo); lg <- sapply(ids, function(i) mean(zy[vec[[i]]]))
  biv_global_p(zx, lg)
}
H <- which(!is.na(G$cambio) & G$con_mov)
g <- biv_global(G$cambio[H], G$v_aumento, H)
r_prop <- cor(G$cambio[H], G$v_aumento[H])
corr_perm <- function(a, b) {
  r <- cor(a, b); nl <- replicate(N_PERM_ESP, cor(sample(a), b)); list(r = r, p = mean(abs(nl) >= abs(r)))
}
ROB <- list(correlacion_propia = corr_perm(G$cambio[H], G$v_aumento[H]))
g_dm <- biv_global(demean(G$cambio[H], G$ent[H]), demean(G$v_aumento, G$ent), H); ROB$dentro_del_estado <- list(I = g_dm$I, p = g_dm$p)
g_nv <- biv_global(G$cambio[H], G$v_nivel, H); ROB$con_nivel <- list(I = g_nv$I, p = g_nv$p)
c5 <- cam_todos$mun[cam_todos$n_1 >= 5 & cam_todos$n_0 >= 5]
H5 <- which(G$cvemun %in% c5 & !is.na(G$cambio))
g5 <- biv_global(G$cambio[H5], G$v_aumento, H5); ROB$min_5_por_grupo <- list(I = g5$I, p = g5$p, municipios = length(H5))
BIV[["Cambio entre generaciones vs. aumento vecino"]] <- list(I_global = g$I, p_global = g$p, corr_propia = r_prop,
                                                             municipios = length(H), robustez = ROB)
registrar(sprintf("  Cambio entre generaciones vs. aumento vecino (%d municipios): I = %+.3f (p = %.3f); corr. propia %+.3f",
                  length(H), g$I, g$p, r_prop))
registrar(sprintf("    robustez: corr. propia p = %.3f; dentro del estado I = %+.3f (p = %.3f); con el nivel I = %+.3f (p = %.3f); n >= 5 por grupo I = %+.3f (p = %.3f, %d mun.)",
                  ROB$correlacion_propia$p, g_dm$I, g_dm$p, g_nv$I, g_nv$p, g5$I, g5$p, length(H5)))
lh <- table(G$NOM_ENT[!is.na(G$qb_v_nivel) & G$qb_v_nivel == 2]); BIV$LH_por_estado <- as.list(sort(lh, decreasing = TRUE))
hh <- table(G$NOM_ENT[!is.na(G$qb_v_nivel) & G$qb_v_nivel == 1]); BIV$HH_por_estado <- as.list(sort(hh, decreasing = TRUE))
registrar("  Baja movilidad rodeada de violencia (LH, nivel): ", paste(names(lh), lh, collapse = ", "))
registrar("  Alta movilidad rodeada de violencia (HH, nivel): ", paste(names(hh), hh, collapse = ", "))

# H. Perfil regional ----
# Perfil regional: en qué regiones del CEEY caen los municipios de cada
# cuadrante. La región de cada entidad es la más frecuente entre sus
# encuestados (región a los 14 años).
titulo("H. DÓNDE CAEN LOS GRUPOS, POR REGIÓN DEL CEEY")
NOMREG <- c("Norte", "Norte-occidente", "Centro-norte", "Centro", "Sur")
reg_ent <- tapply(suppressWarnings(as.numeric(df$region_14)), df$p19, function(v) {
  v <- v[!is.na(v)]; as.numeric(names(sort(table(v), decreasing = TRUE))[1]) })
G$region <- NOMREG[reg_ent[as.character(G$ent)]]
PERFIL <- list()
for (z in list(c("q_v_nivel", "Violencia nivel"), c("q_mov", "Movilidad"), c("qb_v_nivel", "Bivariado nivel"))) {
  q <- c(`1` = "HH", `2` = "LH", `3` = "LL", `4` = "HL")[as.character(G[[z[1]]])]
  tab <- table(factor(G$region, levels = sort(NOMREG)), factor(q, levels = c("HH", "LL", "LH", "HL")))
  PERFIL[[z[2]]] <- lapply(setNames(colnames(tab), colnames(tab)), function(k) as.list(tab[, k]))
  registrar(sprintf("  %s:", z[2])); registrar(paste(capture.output(print(tab)), collapse = "\n"))
}

# I. Derrames ----
# El diseño municipal con la violencia del propio municipio, la de sus
# vecinos y el promedio de ambos, todas como desviación de la media de la
# entidad. Errores agrupados por municipio y, como alternativa, por entidad.
titulo("I. DERRAMES: VIOLENCIA DE LOS MUNICIPIOS VECINOS")
Mm <- leer_limpio("muestra_municipal")
tdum <- dummies(Mm$tam, "t_"); for (cc in colnames(tdum)) Mm[[cc]] <- tdum[, cc]; TAMS <- colnames(tdum)
lag_aum <- sapply(seq_len(N), function(i) mean(G$v_aumento_crudo[vec[[i]]]))
lag_niv <- sapply(seq_len(N), function(i) mean(G$v_nivel_crudo[vec[[i]]]))
Mm <- Mm[Mm$mun %in% G$cvemun, ]
pos <- match(Mm$mun, G$cvemun)
Mm$D_aum <- intraestatal(G$v_aumento_crudo[pos], Mm$p19); Mm$L_aum <- intraestatal(lag_aum[pos], Mm$p19)
Mm$A_aum <- intraestatal((G$v_aumento_crudo[pos] + lag_aum[pos]) / 2, Mm$p19)
Mm$D_niv <- intraestatal(G$v_nivel_crudo[pos], Mm$p19); Mm$L_niv <- intraestatal(lag_niv[pos], Mm$p19)
ajustar_varios <- function(d, Ds, cl = "mun") {
  X <- cbind(const = 1, r_ori = d$r_ori)
  for (D in Ds) { dos <- d[[D]] * d$frac; X <- cbind(X, dos, d$r_ori * dos); colnames(X)[ncol(X) - 1:0] <- paste0(c("t_", "b_"), D) }
  X <- cbind(X, bloque_fijos(d, tams = TAMS))
  m <- mco_agrupado(d$r_des, X, d$factor, d[[cl]])
  out <- list()
  for (D in Ds) {
    k <- sd(d[[D]]); r <- c(1, 0.25); names(r) <- paste0(c("t_", "b_"), D); cl25 <- comb_lineal(m, r)
    out[[D]] <- list(b3 = m$coef[[paste0("b_", D)]] * k, se = m$se[[paste0("b_", D)]] * k,
                     p25 = cl25$est * k * 100, se_p25 = cl25$se * k * 100)
  }
  out
}
DERR <- list()
for (z in list(list("propio", "(1) Sólo el municipio propio", "D_aum"), list("propio_y_vecinos", "(2) Propio y vecinos, juntos", c("D_aum", "L_aum")),
               list("vecinos", "(3) Sólo los vecinos", "L_aum"), list("area", "(4) El área: promedio de propio y vecinos", "A_aum"),
               list("nivel_propio_y_vecinos", "(5) Nivel 2007-17, propio y vecinos", c("D_niv", "L_niv")))) {
  r <- ajustar_varios(Mm, z[[3]]); re <- ajustar_varios(Mm, z[[3]], cl = "p19")
  for (D in z[[3]]) { r[[D]]$se_entidad <- re[[D]]$se; r[[D]]$se_p25_entidad <- re[[D]]$se_p25
    registrar(sprintf("  %-44s %-6s b3 %+.4f (%.4f)  p25 %+5.2f (%.2f)", z[[2]], D, r[[D]]$b3, r[[D]]$se, r[[D]]$p25, r[[D]]$se_p25)) }
  DERR[[z[[1]]]] <- list(etiq = z[[2]], terminos = r)
}
registrar(sprintf("  Correlación intraestatal propia-vecinos (aumento): %.2f", cor(Mm$D_aum, Mm$L_aum)))
}  # fin de las secciones que usan la encuesta

# J. Índice municipal de cuatro delitos ----
# Moran y LISA del índice y de cada delito, y el bivariado de la movilidad
# contra el índice de los vecinos. Se guarda bajo la clave 'espacial2'.
titulo("J. ÍNDICE MUNICIPAL DE CUATRO DELITOS DEL SESNSP, 2011-2017")
DEL <- c(homicidio = "Homicidio doloso", extorsion = "Extorsión", secuestro = "Secuestro", robo_carr = "Robo en carreteras con violencia")
OUT2 <- list(moran = list(), lisa = list(), bivariado = list())
ok4 <- !is.na(G$v4)
if (!all(ok4)) registrar(sprintf("  Aviso: %d municipios sin índice; se usa el submapa", sum(!ok4)))
W4 <- if (all(ok4)) Wq else subset(Wq, ok4, zero.policy = TRUE)
OUT2$moran <- moran(G$v4[ok4], W4, "Índice de cuatro delitos", OUT2$moran)
for (k in names(DEL)) OUT2$moran <- moran(G[[paste0(k, "_z")]][ok4], W4, paste0("  ", DEL[[k]]), OUT2$moran)
OUT2$moran <- moran(demean(G$v4, G$ent)[ok4], W4, "Índice de cuatro delitos, dentro del estado", OUT2$moran)
l <- lisa(G$v4[ok4], W4, "Índice de cuatro delitos"); OUT2$lisa[["Índice de cuatro delitos"]] <- l$res
G$q_v4 <- NA; G$q_v4[ok4] <- l$q
LISA_DEL <- list()
for (k in names(DEL)) {
  l <- lisa(G[[paste0(k, "_z")]][ok4], W4, DEL[[k]])
  G[[paste0("q_", k)]] <- NA; G[[paste0("q_", k)]][ok4] <- l$q          # para el mapa de cada delito
  mm <- spdep::moran.mc(G[[paste0(k, "_z")]][ok4], W4, nsim = N_PERM_ESP, zero.policy = TRUE)
  LISA_DEL[[DEL[[k]]]] <- c(list(moran = unname(mm$statistic)), l$res)
  if (k %in% c("extorsion", "secuestro")) OUT2$lisa[[DEL[[k]]]] <- l$res
}
if (all(ok4) && HAY_EMOVI) {
  b <- bivariado(S$mov, idx_S, G$v4, "Movilidad vs. índice vecino"); OUT2$bivariado[["Movilidad vs. índice de cuatro delitos"]] <- b$res
}
hh_n <- which(G$q_v_nivel == 1); hh_4 <- which(!is.na(G$q_v4) & G$q_v4 == 1)
OUT2$lisa$coincidencia_HH_con_inegi <- list(ambos = length(intersect(hh_n, hh_4)), indice = length(hh_4), inegi = length(hh_n))
registrar(sprintf("  Alto-alto del índice que también lo son del homicidio INEGI: %d de %d", length(intersect(hh_n, hh_4)), length(hh_4)))
bivariado_dentro <- function(x_S, ent_S, idx_S, y_todo, etq) {
  zx <- zscore_pob(demean(x_S, ent_S)); zy <- zscore_pob(demean(y_todo, G$ent))
  lag <- sapply(idx_S, function(i) mean(zy[vec[[i]]])); g <- biv_global_p(zx, lag)
  registrar(sprintf("  %-50s I = %+.3f (p = %.3f)", etq, g$I, g$p))
  list(I_global = g$I, p_global = g$p)
}
if (all(ok4) && HAY_EMOVI) {
  OUT2$bivariado[["Movilidad vs. índice, dentro del estado"]] <- bivariado_dentro(S$mov, S$ent, idx_S, G$v4, "  dentro del estado")
  G$qb_v4 <- NA; G$qb_v4[idx_S] <- b$qs
  lh4 <- table(G$NOM_ENT[!is.na(G$qb_v4) & G$qb_v4 == 2]); OUT2$bivariado$LH_indice_por_estado <- as.list(sort(lh4, decreasing = TRUE))
}

# K. Riqueza del hogar por municipio de origen ----
# K y L usan la encuesta.
if (HAY_EMOVI) {
# Riqueza promedio del hogar de origen (rango de activos a los 14, 0-100) y de
# los hogares actuales (rango de destino) por municipio de origen, con el mismo
# encogimiento de Bayes empírico que la movilidad, hacia la media nacional.
titulo("K. RIQUEZA DEL HOGAR POR MUNICIPIO DE ORIGEN")
P$ori100 <- P$r_ori * 100; P$des100 <- P$r_des * 100
media_eb <- function(col) {
  t <- por_municipio(P, col); centro <- sum(P[[col]] * P$factor) / sum(P$factor)
  e <- encoger(t, centro)
  registrar(sprintf("  %s: desviación real entre municipios %.1f puntos; fiabilidad media con n >= %d: %.2f",
                    col, sqrt(e$tau2), MIN_N_MOV, mean(e$lam[t$n >= MIN_N_MOV])))
  setNames(e$est, t$mun)
}
G$riq_ori <- media_eb("ori100")[as.character(G$cvemun)]; G$riq_des <- media_eb("des100")[as.character(G$cvemun)]
S <- G[idx_S, ]
registrar(sprintf("  Correlaciones entre municipios: origen-destino %+.3f; origen-movilidad %+.3f; destino-movilidad %+.3f; origen-violencia %+.3f; destino-violencia %+.3f",
                  cor(S$riq_ori, S$riq_des), cor(S$riq_ori, S$mov), cor(S$riq_des, S$mov), cor(S$riq_ori, S$v_nivel), cor(S$riq_des, S$v_nivel)))
RIQ <- list(c("riq_ori", "Riqueza de origen (hogar a los 14)", "Riqueza de origen"), c("riq_des", "Riqueza de destino (hoy)", "Riqueza de destino"))
for (z in RIQ) {
  OUT2$moran <- moran(S[[z[1]]], Wk, z[2], OUT2$moran)
  OUT2$moran <- moran(demean(S[[z[1]]], S$ent), Wk, paste0(z[2], ", dentro del estado"), OUT2$moran)
}
for (z in RIQ) { l <- lisa(S[[z[1]]], Wk, z[3]); OUT2$lisa[[z[3]]] <- l$res; G[[paste0("q_", z[1])]] <- NA; G[[paste0("q_", z[1])]][idx_S] <- l$q }
registrar("  Bivariados (primera letra = riqueza del municipio; segunda = violencia alrededor)")
for (z in RIQ) for (y in list(c("v_nivel", "homicidio INEGI 2007-17"), c("v_aumento", "aumento INEGI"), c("v4", "índice de cuatro delitos"))) {
  if (anyNA(G[[y[1]]])) next
  clave <- paste0(z[3], " vs. ", y[2])
  b2 <- bivariado(S[[z[1]]], idx_S, G[[y[1]]], clave); OUT2$bivariado[[clave]] <- b2$res
  if (y[1] %in% c("v_nivel", "v4")) { cq <- paste0("qb_", z[1], "_", y[1]); G[[cq]] <- NA; G[[cq]][idx_S] <- b2$qs }
  OUT2$bivariado[[paste0(clave, ", dentro del estado")]] <- bivariado_dentro(S[[z[1]]], S$ent, idx_S, G[[y[1]]], "  dentro del estado")
}

# L. Triple diferencia con el índice de cuatro delitos ----
# El diseño municipal con el homicidio del SESNSP (suavizado) y con el índice
# de cuatro delitos, como desviaciones de la media de la entidad.
M4 <- leer_limpio("muestra_municipal")
for (cc in colnames(tdum)) M4[[cc]] <- dummies(M4$tam, "t_")[, cc]
M4 <- M4[M4$mun %in% G$cvemun, ]
M4$D4 <- intraestatal(G$v4[match(M4$mun, G$cvemun)], M4$p19)
M4$Dh <- intraestatal(G$homicidio_z[match(M4$mun, G$cvemun)], M4$p19)
M4 <- M4[!is.na(M4$D4), ]
OUT2$triple_diferencia <- list()
for (z in list(c("Dh", "Homicidio doloso SESNSP, 2011-17 (suavizado)"), c("D4", "Índice de cuatro delitos, 2011-17"))) {
  dos <- M4[[z[1]]] * M4$frac
  X <- cbind(const = 1, r_ori = M4$r_ori, trat = dos, b3 = M4$r_ori * dos, bloque_fijos(M4, tams = TAMS))
  m <- mco_agrupado(M4$r_des, X, M4$factor, M4$mun); k <- sd(M4[[z[1]]])
  cl25 <- comb_lineal(m, c(trat = 1, b3 = 0.25)); p25 <- cl25$est * k * 100; se25 <- cl25$se * k * 100
  ev <- estudio_eventos(M4, intens_col = z[1], cl = "mun", tams = TAMS, escala_k = k)
  OUT2$triple_diferencia[[z[2]]] <- list(b3 = m$coef[["b3"]] * k, se = m$se[["b3"]] * k, p25 = p25, se_p25 = se25,
                                         ic_bajo = p25 - 1.96 * se25, ic_alto = p25 + 1.96 * se25, F = ev$F, p = ev$p, n = nrow(M4))
  registrar(sprintf("  %-46s b3 %+.4f (%.4f)  p25 %+5.2f (%.2f)  F %.2f p %.3f", z[2], m$coef[["b3"]] * k, m$se[["b3"]] * k, p25, se25, ev$F, ev$p))
}

}  # fin de K y L

# Salidas ----
sf::st_write(G, file.path(RUTAS$tablas, "espacial_municipios.gpkg"), delete_dsn = TRUE, quiet = TRUE)
write.csv(sf::st_drop_geometry(G), file.path(RUTAS$tablas, "espacial_municipios.csv"), row.names = FALSE)
R <- list(espacial = list(municipios = N, min_n_movilidad = MIN_N_MOV, municipios_movilidad = length(idx_S),
                          permutaciones = N_PERM_ESP, periodos = list(pre = PERIODO_PRE, post = PERIODO_POST), tau_movilidad = if (HAY_EMOVI) sqrt(en$tau2) else NA, ruido_movilidad = if (HAY_EMOVI) sqrt(en$s2) else NA,
                          fiabilidad_media = if (HAY_EMOVI) mean(Tm$fiab[Tm$n >= MIN_N_MOV]) else NA, moran = MORAN, lisa = LISA,
                          bivariado = BIV, perfil_regional = PERFIL, derrames = DERR,
                          pendiente_base_municipal = if (HAY_EMOVI) pendiente(Mm$r_ori, Mm$r_des, Mm$factor) else NA),
          espacial2 = OUT2, delitos_separados = list(lisa = LISA_DEL))
guardar_resultado("espacial", R)
escribir_log("17_espacial")
