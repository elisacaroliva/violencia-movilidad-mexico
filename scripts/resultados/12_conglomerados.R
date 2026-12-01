# 12_conglomerados.R — agrupamiento de las trayectorias estatales de violencia
#
# Propósito
#   La dosis supone que el repunte empezó en 2007 en todo el país. El
#   agrupamiento de las 32 trayectorias del índice (1997-2017) contrasta ese
#   supuesto sin mirar la movilidad. Cada trayectoria se estandariza dentro de
#   su entidad para separar la FORMA (cuándo sube) del NIVEL.
#
# Procedimiento y validación
#   * Ward jerárquico; correlación cofenética (qué tan bien el árbol conserva
#     las distancias originales).
#   * Silueta de Ward y de k-medias para k = 2 a 8: valores menores a 0.25
#     indican estructura débil (Kaufman y Rousseeuw).
#   * Acuerdo entre algoritmos (Rand ajustado) y estabilidad en 500 submuestras
#     del 80 % de las entidades.
#   * DBSCAN con varios radios, como contraste sin número fijo de grupos.
#   * El modelo principal dentro de cada conglomerado, con permutación de la
#     intensidad solo entre las entidades del grupo.
#   Los conglomerados se numeran del más grande al más pequeño.
# Salida: output/resultados/conglomerados.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("12. CONGLOMERADOS DE TRAYECTORIAS")
if (!requireNamespace("cluster", quietly = TRUE)) stop("Instala el paquete 'cluster'")

panel <- leer_limpio("panel_sesnsp")
intens <- leer_limpio("intensidad_estatal")
if (HAY_EMOVI) {                    # la triple diferencia por conglomerado usa la encuesta
  M <- leer_limpio("muestra_estatal")
  K <- sd(tapply(M$intens, M$p19, function(x) x[1]))
}

# Matriz de trayectorias ----
# W: índice de violencia por entidad (renglones) y año (columnas). Fm: cada
# renglón estandarizado (media 0, d.e. 1), de modo que dos entidades con la
# misma forma y distinto nivel quedan iguales.
W <- tapply(panel$indice, list(panel$cve, panel$year), mean)
anios <- as.integer(colnames(W))
Fm <- t(apply(W, 1, function(x) (x - mean(x)) / sd(x)))
Xc <- Fm
registrar(sprintf("  Matriz: %d entidades x %d años (%d-%d)", nrow(Xc), ncol(Xc), min(anios), max(anios)))
# Agrupamiento jerárquico de Ward sobre distancias euclidianas.
D <- dist(Xc)
h <- hclust(D, method = "ward.D2")
coph <- cor(D, cophenetic(h))
registrar(sprintf("  Ward. Correlación cofenética: %.3f", coph))

# Validación del número de grupos ----
# Silueta media para k = 2 a 8 con Ward y con k-medias.
sil <- function(lab) mean(cluster::silhouette(lab, D)[, 3])
sil_w <- list(); sil_k <- list(); set.seed(SEMILLA)
for (k in 2:8) {
  etw <- cutree(h, k)
  sil_w[[as.character(k)]] <- sil(etw)
  km <- kmeans(Xc, centers = k, nstart = 50, iter.max = 300)
  sil_k[[as.character(k)]] <- sil(km$cluster)
  registrar(sprintf("  k=%d: silueta Ward %.3f  k-medias %.3f  tamaños Ward %s", k, sil_w[[as.character(k)]],
                    sil_k[[as.character(k)]], paste(sort(table(etw), decreasing = TRUE), collapse = "/")))
}
# Partición elegida (k = K_CONGLOM) y su estabilidad: acuerdo con k-medias
# (Rand ajustado) y acuerdo medio con Ward en submuestras del 80 % de las
# entidades.
ward <- cutree(h, K_CONGLOM)
# Numeración: 1 = el conglomerado con más entidades (empates por año de pico)
tam_cg <- table(ward)
pico_cg <- sapply(names(tam_cg), function(g) anios[which.max(colMeans(Fm[ward == as.integer(g), , drop = FALSE]))])
orden <- names(tam_cg)[order(-as.numeric(tam_cg), pico_cg)]
ward <- match(as.character(ward), orden)
names(ward) <- rownames(Xc)
set.seed(SEMILLA)
km3 <- kmeans(Xc, centers = K_CONGLOM, nstart = 50, iter.max = 300)
ari <- rand_ajustado(ward, km3$cluster)
set.seed(SEMILLA)
aris <- replicate(N_SUBMUESTRAS, {
  sel <- sort(sample(nrow(Xc), floor(nrow(Xc) * 0.8)))
  hz <- hclust(dist(Xc[sel, ]), method = "ward.D2")
  rand_ajustado(ward[sel], cutree(hz, K_CONGLOM))
})
registrar(sprintf("  Rand ajustado Ward vs k-medias: %.3f; estabilidad media %.3f, p5 %.3f",
                  ari, mean(aris), quantile(aris, 0.05)))
# DBSCAN estatal con varios radios (eps) y minPts = 3. d4 es la distancia de
# cada entidad a su tercer vecino más cercano (el primer valor ordenado es la
# distancia a sí misma), referencia usual para elegir eps.
d4 <- apply(as.matrix(D), 1, function(r) sort(r)[4])
dbs <- list()
if (requireNamespace("dbscan", quietly = TRUE)) {
  for (eps in c(2.5, 3.0, 3.5, 4.0)) {
    lab <- dbscan::dbscan(Xc, eps = eps, minPts = 3)$cluster
    dbs[[length(dbs) + 1]] <- list(eps = eps, k = length(setdiff(unique(lab), 0)), ruido = sum(lab == 0))
    registrar(sprintf("  DBSCAN eps=%.1f: %d grupo(s), %d entidades como ruido", eps,
                      dbs[[length(dbs)]]$k, dbs[[length(dbs)]]$ruido))
  }
}

# Desempeño del agrupamiento frente al modelo de referencia de una sola
# trayectoria común (k = 1). WSS: suma de cuadrados dentro de los grupos; R2:
# fracción de la variación total entre entidades que explican los grupos;
# Calinski-Harabasz: varianza entre grupos sobre varianza dentro, corregida por
# grados de libertad (más alto, mejor); Davies-Bouldin: parecido promedio de
# cada grupo con su vecino más cercano (más bajo, mejor).
wss_de <- function(X, lab) sum(sapply(unique(lab), function(g) { Y <- X[lab == g, , drop = FALSE]; sum(sweep(Y, 2, colMeans(Y))^2) }))
calinski <- function(X, lab) {
  n <- nrow(X); k <- length(unique(lab)); w <- wss_de(X, lab); b <- sum(sweep(X, 2, colMeans(X))^2) - w
  (b / (k - 1)) / (w / (n - k))
}
davies_bouldin <- function(X, lab) {
  gs <- sort(unique(lab)); cen <- t(sapply(gs, function(g) colMeans(X[lab == g, , drop = FALSE])))
  disp <- sapply(seq_along(gs), function(i) mean(sqrt(rowSums(sweep(X[lab == gs[i], , drop = FALSE], 2, cen[i, ])^2))))
  dc <- as.matrix(dist(cen))
  mean(sapply(seq_along(gs), function(i) max((disp[i] + disp[-i]) / dc[i, -i])))
}
TSS <- sum(sweep(Xc, 2, colMeans(Xc))^2)
metricas <- lapply(1:8, function(k) {
  if (k == 1) return(list(k = 1, wss = TSS, r2 = 0, calinski_harabasz = NA, davies_bouldin = NA))
  lab <- cutree(h, k); w <- wss_de(Xc, lab)
  list(k = k, wss = w, r2 = 1 - w / TSS, calinski_harabasz = calinski(Xc, lab), davies_bouldin = davies_bouldin(Xc, lab))
})
registrar(sprintf("  Suma de cuadrados total (referencia k = 1): %.1f", TSS))
for (m_ in metricas) registrar(sprintf("  k=%d  WSS %7.1f  R2 %.3f  Calinski-Harabasz %s  Davies-Bouldin %s", m_$k, m_$wss, m_$r2,
                                       if (is.na(m_$calinski_harabasz)) "  —  " else sprintf("%6.2f", m_$calinski_harabasz),
                                       if (is.na(m_$davies_bouldin)) "  —  " else sprintf("%.3f", m_$davies_bouldin)))
comprobar("R2 del agrupamiento entre 0 y 1 y no decreciente en k (Ward es jerárquico: cada corte refina al anterior)",
          all(diff(sapply(metricas, `[[`, "r2")) >= -1e-12) && all(sapply(metricas, `[[`, "r2") <= 1))
# Año del pico de la trayectoria común frente al de cada régimen
pico_ref <- anios[which.max(colMeans(Xc))]
picos <- sapply(sort(unique(ward)), function(g) anios[which.max(colMeans(Xc[ward == g, , drop = FALSE]))])
registrar(sprintf("  Pico de la trayectoria común: %d; picos de los regímenes: %s (amplitud %d años)",
                  pico_ref, paste(picos, collapse = ", "), max(picos) - min(picos)))

# DBSCAN municipal: forma de la trayectoria de homicidios dolosos 2011-2017 de
# cada municipio (log(1 + homicidios), estandarizada dentro del municipio),
# sólo municipios con al menos 35 homicidios en el periodo (5 al año en
# promedio), para que la forma no sea ruido de conteos pequeños.
dbm <- list(); n_dbm <- NA
if (requireNamespace("dbscan", quietly = TRUE)) {
  MESES <- c("ENERO", "FEBRERO", "MARZO", "ABRIL", "MAYO", "JUNIO", "JULIO", "AGOSTO", "SEPTIEMBRE", "OCTUBRE", "NOVIEMBRE", "DICIEMBRE")
  sm_ <- data.table::fread(ARCHIVOS$sesnsp_mun, encoding = "Latin-1", showProgress = FALSE, colClasses = "character")
  names(sm_)[1] <- "ANIO"
  tot <- rowSums(sapply(MESES, function(mm) suppressWarnings(as.numeric(sm_[[mm]]))), na.rm = TRUE)
  sel <- sm_$MODALIDAD == "HOMICIDIOS" & sm_$TIPO == "DOLOSOS" & as.integer(sm_$ANIO) %in% ANIOS_SESNSP_MUN
  Wm <- tapply(tot[sel], list(as.integer(sm_$INEGI[sel]), as.integer(sm_$ANIO[sel])), sum); Wm[is.na(Wm)] <- 0
  Wm <- Wm[rowSums(Wm) >= 35, , drop = FALSE]
  Lm <- log1p(Wm); sdm <- apply(Lm, 1, sd)
  Xm <- sweep(Lm[sdm > 0, , drop = FALSE], 1, rowMeans(Lm[sdm > 0, , drop = FALSE])) / sdm[sdm > 0]
  n_dbm <- nrow(Xm)
  for (eps in c(0.8, 1.0, 1.2)) {
    lab <- dbscan::dbscan(Xm, eps = eps, minPts = 10)$cluster
    dbm[[length(dbm) + 1]] <- list(eps = eps, k = length(setdiff(unique(lab), 0)), share_ruido = mean(lab == 0))
    registrar(sprintf("  DBSCAN municipal (%d municipios) eps=%.1f: %d grupo(s), %.0f%% como ruido", n_dbm, eps,
                      dbm[[length(dbm)]]$k, 100 * dbm[[length(dbm)]]$share_ruido))
  }
}

# Perfiles de los conglomerados ----
# Para cada conglomerado: número de entidades, año del pico de su trayectoria
# media, intensidad media 2007-2017 y entidades que lo forman.
ABREV <- ABREV_ENT
perfiles <- lapply(sort(unique(ward)), function(cg) {
  ent <- as.integer(names(ward)[ward == cg])
  perfil <- colMeans(Fm[as.character(ent), , drop = FALSE])
  list(cg = cg, n_entidades = length(ent), pico = anios[which.max(perfil)],
       intensidad_media = mean(intens$intens[match(ent, intens$cve)]), entidades = ABREV[ent])
})
for (p in perfiles) registrar(sprintf("  Conglomerado %d (%d entidades) pico %d, intensidad media %+.3f: %s",
                                      p$cg, p$n_entidades, p$pico, p$intensidad_media, paste(p$entidades, collapse = ", ")))

# Triple diferencia dentro de cada conglomerado ----
# El modelo principal estimado solo con las entidades del conglomerado; la
# permutación reasigna la intensidad entre esas mismas entidades.
porcg <- list()
if (HAY_EMOVI) {
  M$cg <- ward[as.character(M$p19)]
  for (cg in sort(unique(ward))) {
    s <- M[M$cg == cg, ]
    r <- tryCatch({
      X <- cbind(const = 1, r_ori = s$r_ori, dosis = s$dosis, b3 = s$r_ori * s$dosis, bloque_fijos(s))
      m <- mco_agrupado(s$r_des, X, s$factor, s$p19)
      pm <- permutar_intensidad(s)
      list(nombre = sprintf("Cluster %d (peak %d)", cg, perfiles[[which(sapply(perfiles, `[[`, "cg") == cg)]]$pico),
           b3 = m$coef[["b3"]] * K, se = m$se[["b3"]] * K, t = m$coef[["b3"]] / m$se[["b3"]], n = nrow(s),
           cg = cg, entidades = length(unique(s$p19)), p_perm = pm$p, b3_perm = unname(pm$real[1]) * K)
    }, error = function(e) { registrar("  Conglomerado ", cg, ": no estimable (", conditionMessage(e), ")"); NULL })
    if (!is.null(r)) {
      registrar(sprintf("  %-28s b3 %+.4f (%.4f)  n %d  p perm %.3f", r$nombre, r$b3, r$se, r$n, r$p_perm))
      porcg[[length(porcg) + 1]] <- r
    }
  }
}

# Comprobaciones y salidas ----
comprobar("Las trayectorias están estandarizadas dentro de cada entidad", max(abs(rowMeans(Fm))) < 1e-10)
comprobar("Los conglomerados cubren las 32 entidades sin traslape", length(ward) == 32 && sum(table(ward)) == 32)
comprobar("Correlación cofenética entre 0 y 1 y siluetas entre -1 y 1",
          coph >= 0 && coph <= 1 && all(abs(unlist(c(sil_w, sil_k))) <= 1))
diagnostico("Silueta máxima de Ward y su k", sprintf("(%.3f con k = %s; < 0.25 indica estructura débil)",
                                                    max(unlist(sil_w)), names(sil_w)[which.max(unlist(sil_w))]))
if (length(porcg)) guardar_tabla(filas_a_df(porcg), "t8_por_conglomerado")
guardar_tabla(data.frame(k = 2:8, silueta_ward = unlist(sil_w), silueta_kmedias = unlist(sil_k)), "t9_silueta")
write.csv(data.frame(cve = as.integer(names(ward)), cg = ward), file.path(RUTAS$tablas, "conglomerados_entidad.csv"), row.names = FALSE)
saveRDS(list(ward = ward, Fm = Fm, h = h), file.path(RUTAS$clean, "conglomerados.rds"))

R <- list(conglomerados = list(
  n_entidades = nrow(Xc), anios = c(min(anios), max(anios)), cofenetica = coph,
  silueta_ward = sil_w, silueta_kmedias = sil_k, k_elegido = K_CONGLOM, ari_ward_kmedias = ari,
  estabilidad_ari_media = mean(aris), estabilidad_ari_p5 = unname(quantile(aris, 0.05)),
  dbscan = dbs, perfiles = perfiles, por_conglomerado = porcg, d4_mediana = median(d4),
  metricas_vs_referencia = metricas, pico_referencia = pico_ref, amplitud_picos = max(picos) - min(picos),
  dbscan_municipal = dbm, n_municipios_dbscan = n_dbm))
guardar_resultado("conglomerados", R)
escribir_log("12_conglomerados")
