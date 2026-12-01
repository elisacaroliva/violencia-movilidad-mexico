# 24_revision_comentarios.R — pruebas adicionales de identificación del
#                             diseño municipal
#
# Propósito
#   Poner a prueba los supuestos de identificación del diseño principal
#   (aumento de homicidios del INEGI, municipios comparados dentro de su
#   entidad). Parte de la misma especificación que el script 14 y cambia una
#   cosa a la vez. Cada bloque es una prueba:
#
#   A. Diferencias permanentes entre municipios
#      A1. Se agregan la medida municipal sola (V) y su interacción con el
#          rango de origen (V x r). Con ellas, beta3 sólo usa la variación
#          entre cohortes dentro del municipio: una pendiente que ya era
#          distinta antes del repunte queda absorbida.
#      A2. Efectos fijos de municipio y de municipio por rango de origen, en
#          lugar de los de entidad. Es la versión más exigente; cuesta
#          precisión porque cada municipio aporta su propia pendiente.
#      A3. Prueba directa entre cohortes no expuestas: ¿la pendiente de las
#          generaciones cuya ventana cerró antes de 2007 ya variaba con el
#          aumento que vendría después?
#   B. Inferencia con correlación espacial
#      B1. Errores de Conley (1999) con núcleo de Bartlett y distancias de
#          corte de 50, 100 y 200 km entre centroides municipales.
#      B2. Errores agrupados por entidad (el script 14 también los calcula;
#          aquí se reportan junto con los de Conley).
#   C. Construcción de la exposición
#      C1. Exposición anual por cohorte: el promedio, dentro de la ventana de
#          los 10 a los 18 años de cada persona, del aumento anual de la tasa
#          de su municipio respecto de 1990-2006 (sólo años >= 2007).
#      C2. Ventana de los 14 a los 18 años: la exposición empieza cuando ya se
#          midió el hogar de origen, de modo que la violencia no pudo alterar
#          la variable de origen.
#      C3. ¿La violencia vivida entre los 10 y los 13 años cambió el rango de
#          origen (medido a los 14)?
#   D. Muestra
#      D1. Incluye a quienes migraron a otra entidad, con la exposición del
#          municipio donde vivían a los 14 años.
#      D2. Heterogeneidad por sexo (modelo completamente interactuado).
#   E. Equilibrio municipal previo al repunte (un renglón por característica,
#      a nivel municipio, con efectos fijos de entidad).
#
# Correspondencia con el artículo: cuadro 3 (renglones 2 a 5, 7, 8, 11 y 13),
# cuadro A2 y las cifras de las secciones 4.3 (A3) y 4.5 (C3).
# Salida: output/resultados/revision_comentarios.rds y .json (clave
#         'revision_comentarios' de output/resultados.json). Tablas:
#         output/tablas/cuadro3_revision_comentarios.csv y
#         output/tablas/cuadroA2_equilibrio_municipal.csv.
# Requiere: la muestra municipal de 05 (necesita la ESRU-EMOVI 2023), las
#           defunciones de 04, la población municipal de 01 y el mapa de
#           data/raw/geo. No depende de los resultados de otros scripts; si ya
#           corrió el 14, comprueba que la especificación base lo reproduce.

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("24. PRUEBAS ADICIONALES DEL DISEÑO MUNICIPAL (REVISIÓN)")
exigir_poblacion_municipal()

# Datos y medida principal ----
# aum_crudo: log(1 + tasa 2007-2017) - log(1 + tasa 1990-2006), sin
# estandarizar; D_aum: la misma medida dentro de la entidad (script 14).
M <- leer_limpio("muestra_municipal")
inegi <- leer_limpio("inegi_municipal")
tdum <- dummies(M$tam, "t_"); for (cc in colnames(tdum)) M[[cc]] <- tdum[, cc]; TAMS <- colnames(tdum)
post <- inegi$post[match(M$mun, inegi$cvemun)]; pre <- inegi$pre[match(M$mun, inegi$cvemun)]
M$aum_crudo <- log1p(post) - log1p(pre)
M$D_aum <- intraestatal(M$aum_crudo, M$p19)
M <- M[!is.na(M$D_aum), ]
PEND <- pendiente(M$r_ori, M$r_des, M$factor)
K <- sd(M$D_aum)                       # escala: una d.e. de la medida principal
R <- list()

# Estimador común: devuelve beta3 y el efecto en p25 por d.e. de la medida
# principal. 'X0' son los controles; 'dosis' ya viene multiplicada por la
# fracción de la ventana.
estimar <- function(d, dosis, X0, cl = d$mun, k = K) {
  X <- cbind(const = 1, r_ori = d$r_ori, trat = dosis, b3 = d$r_ori * dosis, X0)
  m <- mco_agrupado(d$r_des, X, d$factor, cl)
  c25 <- comb_lineal(m, c(trat = 1, b3 = 0.25))
  list(b3 = m$coef[["b3"]] * k, se = m$se[["b3"]] * k,
       ic = m$coef[["b3"]] * k + c(-1.96, 1.96) * m$se[["b3"]] * k,
       p25 = c25$est * k * 100, se_p25 = c25$se * k * 100, n = nrow(d),
       municipios = length(unique(d$mun)), modelo = m)
}
limpio <- function(r) { r$modelo <- NULL; r }
reng <- function(etq, r) registrar(sprintf("  %-55s b3 %+.4f (%.4f) IC [%+.3f, %+.3f] | p25 %+5.2f (%.2f) | n %d",
                                         etq, r$b3, r$se, r$ic[1], r$ic[2], r$p25, r$se_p25, r$n))

# Especificación base ----
# Debe reproducir el diseño principal del script 14; si su salida existe, se
# compara contra ella.
base <- estimar(M, M$D_aum * M$frac, bloque_fijos(M, tams = TAMS))
reng("Base (script 14)", base)
ref14 <- file.path(RUTAS$resultados, "municipal_inegi.rds")
if (file.exists(ref14)) {
  b14 <- readRDS(ref14)$municipal_inegi$estimaciones$aum
  comprobar("La especificación base reproduce el diseño principal del script 14",
            abs(base$b3 - b14$b3) < 1e-8 && abs(base$se - b14$se) < 1e-8,
            sprintf("(b3 %.6f frente a %.6f)", base$b3, b14$b3))
}
R$base <- limpio(base)

# A. Diferencias permanentes ----
titulo("A. DIFERENCIAS PERMANENTES ENTRE MUNICIPIOS")
A1 <- estimar(M, M$D_aum * M$frac, cbind(bloque_fijos(M, tams = TAMS), V = M$D_aum, Vr = M$D_aum * M$r_ori))
reng("A1. + V y V x rango de origen", A1); R$A1_V_Vr <- limpio(A1)

# A2: los efectos fijos de entidad (y entidad x rango) se sustituyen por los
# de municipio (y municipio x rango); se conservan los de año de nacimiento
# (y año x rango) y los de tamaño de localidad.
Fm <- dummies(M$mun, "m_"); Fmr <- Fm * M$r_ori; colnames(Fmr) <- paste0("mr_", colnames(Fm))
C <- dummies(as.integer(M$nac), "c_"); Cr <- C * M$r_ori; colnames(Cr) <- paste0("rc_", colnames(C))
Tm <- do.call(cbind, lapply(TAMS, function(cc) cbind(M[[cc]], M[[cc]] * M$r_ori)))
A2 <- estimar(M, M$D_aum * M$frac, cbind(Fm, Fmr, C, Cr, Tm))
reng("A2. EF de municipio y municipio x rango", A2); R$A2_ef_municipio <- limpio(A2)
registrar(sprintf("      municipios con una sola persona (su pendiente no se identifica): %d",
                  sum(table(M$mun) == 1)))

# A3. Cohortes sin exposición: r_des ~ r_ori + V + V x r + controles
P0 <- M[M$frac == 0, ]
X <- cbind(const = 1, r_ori = P0$r_ori, V = P0$D_aum, Vr = P0$D_aum * P0$r_ori, bloque_fijos(P0, tams = TAMS))
m <- mco_agrupado(P0$r_des, X, P0$factor, P0$mun)
R$A3_pendiente_previa <- list(coef = m$coef[["Vr"]] * K, se = m$se[["Vr"]] * K,
                              p = pval_normal(m$coef[["Vr"]], m$se[["Vr"]]), n = nrow(P0))
registrar(sprintf("  A3. Cohortes no expuestas: V x rango %+.4f (%.4f), p = %.3f, n = %d",
                  R$A3_pendiente_previa$coef, R$A3_pendiente_previa$se, R$A3_pendiente_previa$p, nrow(P0)))

# B. Errores de Conley ----
# Matriz de varianzas tipo sándwich en la que los productos de las
# contribuciones de dos municipios se ponderan con el núcleo de Bartlett,
# 1 - distancia / corte (cero más allá del corte). Las contribuciones son las
# sumas por municipio de X' w e del modelo base. Distancias entre puntos
# interiores de cada municipio, en kilómetros (proyección EPSG 6372).
titulo("B. ERRORES CON CORRELACIÓN ESPACIAL")
if (requireNamespace("sf", quietly = TRUE) && file.exists(ARCHIVOS$geo_zip)) {
  G <- sf::st_read(paste0("/vsizip/", ARCHIVOS$geo_zip, "/mexico.json"), quiet = TRUE)
  G <- sf::st_transform(G, 6372)
  cen <- suppressWarnings(sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(G))))
  G <- data.frame(cvemun = as.integer(G$CVEGEO), x = cen[, 1] / 1000, y = cen[, 2] / 1000)
  mb <- base$modelo
  Xv <- cbind(const = 1, r_ori = M$r_ori, trat = M$D_aum * M$frac, b3 = M$r_ori * M$D_aum * M$frac,
              bloque_fijos(M, tams = TAMS))[, names(mb$se), drop = FALSE]
  sw <- sqrt(M$factor); Ainv <- solve(crossprod(Xv * sw))
  S <- rowsum(Xv * (M$factor * mb$resid), M$mun, reorder = TRUE)
  um <- as.integer(rownames(S)); xy <- G[match(um, G$cvemun), c("x", "y")]
  comprobar("Todos los municipios de la muestra tienen centroide", !anyNA(xy))
  Dm <- as.matrix(dist(xy))
  R$B1_conley <- list()
  for (corte in c(50, 100, 200)) {
    W <- 1 - Dm / corte; W[W < 0] <- 0                  # núcleo de Bartlett; diagonal = 1
    V <- Ainv %*% (t(S) %*% W %*% S) %*% Ainv
    se <- sqrt(V["b3", "b3"]) * K
    R$B1_conley[[paste0("km", corte)]] <- list(se = se, ic = base$b3 + c(-1.96, 1.96) * se)
    registrar(sprintf("  B1. Conley %3d km: ee de b3 %.4f, IC [%+.3f, %+.3f]", corte, se,
                      base$b3 - 1.96 * se, base$b3 + 1.96 * se))
  }
}
B2 <- estimar(M, M$D_aum * M$frac, bloque_fijos(M, tams = TAMS), cl = M$p19)
reng("B2. Agrupado por entidad", B2); R$B2_entidad <- limpio(B2)

# C. Construcción de la exposición ----
titulo("C. CONSTRUCCIÓN DE LA EXPOSICIÓN")
# C1: tasa anual de homicidio de cada municipio, en log(1 + tasa).
defun <- leer_limpio("defunciones_homicidio")$municipio_ocurrencia
pob <- leer_limpio("pob_municipal_anual")
pa <- merge(pob, defun, by = c("cvemun", "anio"), all.x = TRUE)
pa$homicidios[is.na(pa$homicidios)] <- 0
pa$l <- log1p(pa$homicidios / pa$pob * 1e5)
pre_m <- log1p(inegi$pre); names(pre_m) <- inegi$cvemun
clave <- paste(pa$cvemun, pa$anio); lv <- pa$l; names(lv) <- clave
# Exposición anual: promedio sobre los nueve años de la ventana del aumento
# anual (tasa del año menos la de 1990-2006), contando sólo años >= 2007.
anual <- sapply(seq_len(nrow(M)), function(i) {
  a <- (M$nac[i] + 10):(M$nac[i] + 18); a <- a[a >= PERIODO_POST[1]]
  if (!length(a)) return(0)
  sum(lv[paste(M$mun[i], a)] - pre_m[as.character(M$mun[i])]) / 9
})
comprobar("Exposición anual completa (sin faltantes)", !anyNA(anual))
# Dentro de la entidad y del año de nacimiento, en unidades de la medida principal
M$dos_anual <- (anual - ave(anual, M$p19, M$nac)) / sd(M$aum_crudo)
registrar(sprintf("  Correlación entre la exposición anual y la dosis principal: %.3f",
                  cor(M$dos_anual, M$D_aum * M$frac)))
C1 <- estimar(M, M$dos_anual, bloque_fijos(M, tams = TAMS))
reng("C1. Exposición anual por cohorte y municipio", C1); R$C1_anual <- limpio(C1)
R$C1_anual$cor_con_principal <- cor(M$dos_anual, M$D_aum * M$frac)

# C2: ventana de 14 a 18 años en lugar de 10 a 18.
M$frac14 <- fraccion_ventana(M$nac, 14, 18)
C2 <- estimar(M, M$D_aum * M$frac14, bloque_fijos(M, tams = TAMS))
reng("C2. Ventana de 14 a 18 años", C2); R$C2_ventana_14_18 <- limpio(C2)

# C3: el rango de origen sobre la exposición entre los 10 y los 13 años, con
# efectos fijos de entidad, año de nacimiento y tamaño de localidad. Si la
# violencia de esas edades hubiera cambiado el hogar a los 14, el
# coeficiente sería distinto de cero.
M$frac1013 <- fraccion_ventana(M$nac, 10, 13)
X <- cbind(const = 1, dosis = M$D_aum * M$frac1013, dummies(as.integer(M$p19), "e_"),
           dummies(as.integer(M$nac), "c_"), as.matrix(M[, TAMS]))
m <- mco_agrupado(M$r_ori, X, M$factor, M$mun)
R$C3_origen <- list(coef = m$coef[["dosis"]] * K * 100, se = m$se[["dosis"]] * K * 100,
                    p = pval_normal(m$coef[["dosis"]], m$se[["dosis"]]))
registrar(sprintf("  C3. Rango de origen sobre la exposición entre los 10 y 13 años: %+.2f (%.2f) puntos, p = %.3f",
                  R$C3_origen$coef, R$C3_origen$se, R$C3_origen$p))

# D. Muestra ----
titulo("D. MUESTRA")
# D1: todos los encuestados con municipio a los 14 años válido, vivan hoy o
# no en su entidad de origen. La medida se reconstruye en esa muestra.
E <- leer_limpio("emovi_construida")
E$mun <- suppressWarnings(as.numeric(E$p20_COD))
E <- E[E$p19 <= 32 & !is.na(E$mun) & E$mun >= 1001 & E$mun <= 32999, ]
E <- E[E$mun %in% inegi$cvemun, ]
p21 <- suppressWarnings(as.numeric(E$p21)); p21[is.na(p21)] <- 9; E$tam <- as.integer(p21)
td <- dummies(E$tam, "t_"); for (cc in colnames(td)) E[[cc]] <- td[, cc]
E$D_aum <- intraestatal(log1p(inegi$post[match(E$mun, inegi$cvemun)]) - log1p(inegi$pre[match(E$mun, inegi$cvemun)]), E$p19)
D1 <- estimar(E, E$D_aum * E$frac, bloque_fijos(E, tams = colnames(td)), cl = E$mun, k = sd(E$D_aum))
reng("D1. Con migrantes entre entidades", D1); R$D1_migrantes <- limpio(D1)
R$D1_migrantes$share_migrantes <- sum(E$factor * E$migro) / sum(E$factor)
registrar(sprintf("      migrantes entre entidades en esta muestra: %.1f%%", 100 * R$D1_migrantes$share_migrantes))

# D2: todas las columnas del modelo interactuadas con la indicadora de mujer.
# Los coeficientes de los hombres son los del bloque base; los de las mujeres,
# la suma de ambos bloques; la diferencia, el bloque interactuado.
Xb <- cbind(const = 1, r_ori = M$r_ori, trat = M$D_aum * M$frac, b3 = M$r_ori * M$D_aum * M$frac,
            bloque_fijos(M, tams = TAMS))
Xm <- Xb * M$mujer; colnames(Xm) <- paste0("f_", colnames(Xb))
m <- mco_agrupado(M$r_des, cbind(Xb, Xm), M$factor, M$mun)
h <- comb_lineal(m, c(b3 = 1)); f <- comb_lineal(m, c(b3 = 1, f_b3 = 1)); df <- comb_lineal(m, c(f_b3 = 1))
h25 <- comb_lineal(m, c(trat = 1, b3 = 0.25)); f25 <- comb_lineal(m, c(trat = 1, b3 = 0.25, f_trat = 1, f_b3 = 0.25))
R$D2_sexo <- list(hombres = list(b3 = h$est * K, se = h$se * K, p25 = h25$est * K * 100, se_p25 = h25$se * K * 100),
                  mujeres = list(b3 = f$est * K, se = f$se * K, p25 = f25$est * K * 100, se_p25 = f25$se * K * 100),
                  dif_b3 = list(est = df$est * K, se = df$se * K, p = df$p),
                  F_conjunta = prueba_F(m, c("f_trat", "f_b3")))
with(R$D2_sexo, registrar(sprintf("  D2. Hombres b3 %+.4f (%.4f), p25 %+.2f (%.2f); mujeres b3 %+.4f (%.4f), p25 %+.2f (%.2f); diferencia b3 p = %.3f; conjunta p = %.3f",
     hombres$b3, hombres$se, hombres$p25, hombres$se_p25, mujeres$b3, mujeres$se, mujeres$p25, mujeres$se_p25,
     dif_b3$p, F_conjunta$p)))

# E. Equilibrio municipal ----
# Una observación por municipio. Cada característica previa al repunte se
# regresa sobre la medida principal (en d.e.) con efectos fijos de entidad.
# Las que vienen de la encuesta se calculan con las cohortes no expuestas y
# se ponderan por su número de encuestados; las de población no se ponderan.
titulo("E. EQUILIBRIO DE CARACTERÍSTICAS MUNICIPALES PREVIAS")
P0 <- M[M$frac == 0, ]
wm <- function(v, w, g) tapply(v * w, g, sum, na.rm = TRUE) / tapply(w * !is.na(v), g, sum)
mun_ids <- sort(unique(M$mun))
Z <- data.frame(mun = mun_ids, ent = M$p19[match(mun_ids, M$mun)], V = M$D_aum[match(mun_ids, M$mun)])
pob_m <- function(a) { x <- pob[pob$anio == a, ]; x$pob[match(Z$mun, x$cvemun)] }
Z$log_pob_2005 <- log(pob_m(2005))
Z$crec_pob_90_05 <- 100 * (log(pob_m(2005)) - log(pob_m(1990)))
v0 <- function(v) { x <- wm(P0[[v]], P0$factor, P0$mun); as.numeric(x[as.character(Z$mun)]) }
Z$rango_origen <- v0("r_ori"); Z$rango_destino <- v0("r_des"); Z$rural <- v0("rural"); Z$ed_pad <- v0("ed_pad")
Z$n0 <- as.numeric(table(P0$mun)[as.character(Z$mun)]); Z$n0[is.na(Z$n0)] <- 0
etq <- c(log_pob_2005 = "Log de población, 2005", crec_pob_90_05 = "Crecimiento de la población 1990-2005 (%)",
         rango_origen = "Rango de origen medio, cohortes no expuestas", rango_destino = "Rango de destino medio, cohortes no expuestas",
         rural = "Origen rural, cohortes no expuestas", ed_pad = "Escolaridad de los padres, cohortes no expuestas")
R$E_equilibrio <- list()
for (v in names(etq)) {
  d <- Z[!is.na(Z[[v]]) & (Z$n0 > 0 | v %in% c("log_pob_2005", "crec_pob_90_05")), ]
  Xz <- cbind(const = 1, V = d$V / K, dummies(d$ent, "e_"))
  w <- if (v %in% c("log_pob_2005", "crec_pob_90_05")) rep(1, nrow(d)) else d$n0
  m <- mco_agrupado(d[[v]], Xz, w, d$mun)               # un grupo por municipio = errores robustos
  R$E_equilibrio[[v]] <- list(etiqueta = etq[[v]], coef = m$coef[["V"]], se = m$se[["V"]],
                              p = pval_normal(m$coef[["V"]], m$se[["V"]]), media = mean(d[[v]]), municipios = nrow(d))
  registrar(sprintf("  %-50s %+8.3f (%.3f) p = %.3f; media %.2f; municipios %d", etq[[v]], m$coef[["V"]], m$se[["V"]],
                    R$E_equilibrio[[v]]$p, mean(d[[v]]), nrow(d)))
}

# Salidas ----
# Tablas en CSV: renglones del cuadro 3 que salen de este script y cuadro A2.
ETQ <- c(base = "Especificación principal (cuadro 2, renglón 3)", B2_entidad = "Errores agrupados por entidad",
         A1_V_Vr = "+ medida municipal y medida x rango de origen",
         A2_ef_municipio = "Efectos fijos de municipio y de municipio x rango",
         C1_anual = "Exposición anual de cada cohorte en su municipio", C2_ventana_14_18 = "Ventana de los 14 a los 18 años",
         D1_migrantes = "Con migrantes entre entidades (municipio a los 14 años)")
t3 <- do.call(rbind, lapply(names(ETQ), function(k) with(R[[k]], data.frame(
  clave = k, especificacion = ETQ[[k]], b3 = b3, ee = se, ic_bajo = ic[1], ic_alto = ic[2], p25 = p25, ee_p25 = se_p25, n = n))))
if (!is.null(R$B1_conley)) t3 <- rbind(t3, do.call(rbind, lapply(names(R$B1_conley), function(k) data.frame(
  clave = paste0("B1_conley_", k), especificacion = paste("Errores de Conley, corte de", sub("km", "", k), "km"),
  b3 = base$b3, ee = R$B1_conley[[k]]$se, ic_bajo = R$B1_conley[[k]]$ic[1], ic_alto = R$B1_conley[[k]]$ic[2],
  p25 = NA, ee_p25 = NA, n = base$n))))
t3 <- rbind(t3, with(R$D2_sexo, data.frame(clave = "D2_sexo_diferencia", especificacion = "Diferencia: mujeres menos hombres",
  b3 = dif_b3$est, ee = dif_b3$se, ic_bajo = dif_b3$est - 1.96 * dif_b3$se, ic_alto = dif_b3$est + 1.96 * dif_b3$se,
  p25 = NA, ee_p25 = NA, n = base$n)))
guardar_tabla(t3, "cuadro3_revision_comentarios")
guardar_tabla(do.call(rbind, lapply(R$E_equilibrio, function(e) data.frame(
  caracteristica = e$etiqueta, coef = e$coef, ee = e$se, p = e$p, media = e$media, municipios = e$municipios))),
  "cuadroA2_equilibrio_municipal")

guardar_resultado("revision_comentarios", list(revision_comentarios = R))
registrar("\nListo: output/resultados/revision_comentarios.rds")
escribir_log("24_revision_comentarios")
