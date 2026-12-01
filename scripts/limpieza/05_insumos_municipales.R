# 05_insumos_municipales.R — muestra municipal y medidas de violencia por
#                            municipio
#
# Propósito
#   El diseño estatal tiene dos debilidades: 31 entidades dan poca precisión y
#   el promedio estatal mezcla municipios muy distintos (la mayor parte de la
#   varianza del homicidio que viven los encuestados está DENTRO de su
#   estado). Este script prepara todo lo que necesita el diseño municipal:
#
#   A. Muestra municipal: los encuestados de la muestra analítica con un
#      municipio de residencia a los 14 años válido.
#   B. Tasa de homicidio doloso del SESNSP municipal, 2011-2017, en
#      log(1 + tasa), estandarizada y como desviación de la media de la
#      entidad. Se conserva también el CONTEO, porque medir la violencia
#      municipal por conteos confunde violencia con tamaño de ciudad.
#   C. Tasas de homicidio del INEGI por municipio en 1990-2006 y 2007-2017:
#      defunciones sumadas en el periodo entre población sumada en el periodo.
#      Agregar antes de dividir evita que en municipios chicos la tasa de un
#      año suelto sea casi puro ruido. Un municipio sin registros tiene cero
#      homicidios, no un dato faltante. Lo mismo para hombres de 15 a 39 años.
#   D. Mapa municipal 2020 con las tasas del INEGI suavizadas por Bayes
#      empírico y el índice municipal de cuatro delitos del SESNSP 2011-2017,
#      para la estadística espacial y la prueba del mecanismo por delito.
#   E. Panel estatal de homicidios del INEGI, 1990-2020.
#
# Salidas (data/clean)
#   muestra_municipal.rds, inegi_municipal.rds, mapa_municipios.rds,
#   inegi_estatal.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("05. INSUMOS MUNICIPALES")
exigir_poblacion_municipal()

# Insumos ----
MESES <- c("ENERO", "FEBRERO", "MARZO", "ABRIL", "MAYO", "JUNIO", "JULIO", "AGOSTO",
           "SEPTIEMBRE", "OCTUBRE", "NOVIEMBRE", "DICIEMBRE")
DEL <- c("homicidio", "extorsion", "secuestro", "robo_carr")
pob_mun <- leer_limpio("pob_municipal_anual")
pob_11_17 <- leer_limpio("pob_municipal_2011_2017")
defun <- leer_limpio("defunciones_homicidio")

# B. SESNSP municipal 2011-2017 ----
# Se lee primero porque la muestra municipal (A) usa el total de homicidios
# dolosos 2011-2017 de cada municipio.
s <- data.table::fread(ARCHIVOS$sesnsp_mun, encoding = "Latin-1", showProgress = FALSE, colClasses = "character")
names(s)[1] <- "ANIO"
for (mm in MESES) s[[mm]] <- suppressWarnings(as.numeric(s[[mm]]))
s$total <- rowSums(as.matrix(s[, MESES, with = FALSE]), na.rm = TRUE)
s$ANIO <- as.integer(s$ANIO); s$INEGI <- as.integer(s$INEGI)
filtros <- list(homicidio = s$TIPO == "DOLOSOS" & s$MODALIDAD == "HOMICIDIOS",
                extorsion = s$TIPO == "EXTORSION",
                secuestro = s$TIPO == "SECUESTRO",
                robo_carr = s$MODALIDAD == "ROBO EN CARRETERAS" & s$TIPO == "CON VIOLENCIA")
tot_hom <- s[filtros$homicidio & ANIO %in% ANIOS_SESNSP_MUN, .(tot = sum(total)), by = .(mun = INEGI)]

# A. Muestra municipal ----
# Requiere la encuesta (ESRU-EMOVI); sin ella se construyen sólo las medidas
# municipales de violencia, que usan fuentes públicas.
M <- NULL
if (HAY_EMOVI) {
  M <- leer_limpio("muestra_estatal")
  M$mun <- suppressWarnings(as.numeric(M$p20_COD))
  M <- M[!is.na(M$mun) & M$mun >= 1001 & M$mun <= 32999, ]          # quita códigos de no respuesta
  tot <- tot_hom$tot[match(M$mun, tot_hom$mun)]
  pob <- pob_11_17$pob[match(M$mun, pob_11_17$cvemun)]
  M$Im <- log1p((tot / length(ANIOS_SESNSP_MUN)) / pob * 1e5)        # tasa anual media por 100 000
  M$Im_conteo <- log1p(tot)
  M <- M[!is.na(M$Im), ]
  # Im: medida estandarizada en la muestra; Dm: desviación respecto de la
  # media de la entidad (comparación dentro del estado); dosis_m = Dm x frac.
  M$Im <- zscore(M$Im)
  M$Dm <- M$Im - ave(M$Im, M$p19)
  M$dosis_m <- M$Dm * M$frac
  M$grp <- grupo_nac(M$nac)
  p21 <- suppressWarnings(as.numeric(M$p21)); p21[is.na(p21)] <- 9   # tamaño de localidad a los 14
  M$tam <- as.integer(p21)
  registrar(sprintf("  Muestra municipal: %s personas en %d municipios de origen",
                    format(nrow(M), big.mark = ","), length(unique(M$mun))))
  registrar(sprintf("  Encuestados por municipio: mediana %d, máximo %d",
                    as.integer(median(table(M$mun))), max(table(M$mun))))
  registrar(sprintf("  D.e. de la medida SESNSP: total %.2f, dentro de la entidad %.2f (%.0f%% de la varianza es intraestatal)",
                    sd(M$Im), sd(M$Dm), 100 * var(M$Dm) / var(M$Im)))
  saveRDS(M, file.path(RUTAS$clean, "muestra_municipal.rds"))
}

# C. Tasas del INEGI por municipio ----
# tasa_periodo(): homicidios sumados en [a0, a1] entre población sumada en el
# mismo periodo, por 100 000. Los municipios sin registros cuentan con cero.
tasa_periodo <- function(h, a0, a1) {
  hh <- h[h$anio >= a0 & h$anio <= a1, ]
  e <- tapply(hh$homicidios, hh$cvemun, sum)
  pp <- pob_mun[pob_mun$anio >= a0 & pob_mun$anio <= a1, ]
  p <- tapply(pp$pob, pp$cvemun, sum)
  ee <- as.numeric(e[names(p)]); ee[is.na(ee)] <- 0
  data.frame(cvemun = as.integer(names(p)), e = ee, p = as.numeric(p), tasa = ee / as.numeric(p) * 1e5)
}
hm <- defun$municipio_ocurrencia; hj <- defun$municipio_hombres_15_39
pre <- tasa_periodo(hm, PERIODO_PRE[1], PERIODO_PRE[2]); post <- tasa_periodo(hm, PERIODO_POST[1], PERIODO_POST[2])
inegi <- data.frame(cvemun = pre$cvemun, pre = pre$tasa, post = post$tasa[match(pre$cvemun, post$cvemun)])
inegi$pre_h <- tasa_periodo(hj, PERIODO_PRE[1], PERIODO_PRE[2])$tasa
inegi$post_h <- tasa_periodo(hj, PERIODO_POST[1], PERIODO_POST[2])$tasa[match(inegi$cvemun, post$cvemun)]
registrar(sprintf("  Tasas del INEGI para %d municipios. Mediana 1990-2006: %.1f; 2007-2017: %.1f",
                  nrow(inegi), median(inegi$pre), median(inegi$post)))
registrar(sprintf("  Municipios sin un solo homicidio en 1990-2006: %d", sum(inegi$pre == 0)))
registrar(sprintf("  Correlación entre los log de las tasas de los dos periodos: %+.3f",
                  cor(log1p(inegi$pre), log1p(inegi$post))))
if (!is.null(M)) registrar(sprintf("  Encuestados de la muestra municipal sin tasa del INEGI: %d", sum(!(M$mun %in% inegi$cvemun))))
saveRDS(inegi, file.path(RUTAS$clean, "inegi_municipal.rds"))

# E. Panel estatal INEGI ----
# Homicidios por entidad y año de ocurrencia con la población que resulta de
# sumar los municipios; lo usa el script 13.
pe <- aggregate(pob ~ cve + anio, data = transform(pob_mun, cve = cvemun %/% 1000), FUN = sum)
E <- merge(pe, defun$entidad_ocurrencia, by = c("cve", "anio"), all.x = TRUE)
E$homicidios[is.na(E$homicidios)] <- 0
E$tasa <- E$homicidios / E$pob * 1e5
E <- E[E$anio >= 1990 & E$anio <= 2020, ]
saveRDS(E, file.path(RUTAS$clean, "inegi_estatal.rds"))

# D. Mapa municipal y medidas ----
# El mapa (marco geoestadístico 2020) se proyecta a la cónica conforme de
# Lambert para México (EPSG 6372), en metros, para que distancias y
# vecindades se calculen en un plano.
if (!requireNamespace("sf", quietly = TRUE)) {
  registrar("  AVISO: falta el paquete 'sf'; no se construye el mapa (se omitirán 15 y 17).")
} else {
  G <- sf::st_read(paste0("/vsizip/", ARCHIVOS$geo_zip, "/mexico.json"), quiet = TRUE)
  G <- G[, c("CVEGEO", "CVE_ENT", "NOM_ENT", "NOM_MUN")]
  G$cvemun <- as.integer(G$CVEGEO); G$ent <- as.integer(G$CVE_ENT)
  G <- sf::st_transform(G, 6372)                                  # cónica conforme de Lambert para México, metros
  G <- G[order(G$cvemun), ]
  registrar(sprintf("  Mapa: %d municipios (marco geoestadístico 2020)", nrow(G)))

  # Homicidio INEGI: eventos y población del periodo en el marco del mapa
  ev <- function(tp) list(e = { x <- tp$e[match(G$cvemun, tp$cvemun)]; x[is.na(x)] <- 0; x },
                          p = tp$p[match(G$cvemun, tp$cvemun)])
  po <- ev(post); pr <- ev(pre)
  G$e_post <- po$e; G$p_post <- po$p
  G$tasa_post <- po$e / po$p * 1e5
  G$v_nivel <- log1p(bayes_empirico(po$e, po$p) * 1e5)            # log(1 + tasa suavizada)
  G$v_pre <- log1p(bayes_empirico(pr$e, pr$p) * 1e5)
  G$v_aumento <- G$v_nivel - G$v_pre
  G$v_nivel_crudo <- log1p(po$e / po$p * 1e5)                     # sin suavizar, para la regresión
  G$v_aumento_crudo <- G$v_nivel_crudo - log1p(pr$e / pr$p * 1e5)
  registrar(sprintf("  Municipios del mapa sin población de CONAPO: %d", sum(is.na(po$p))))

  # Índice municipal de cuatro delitos del SESNSP, 2011-2017: tasas suavizadas
  # por Bayes empírico, en logaritmo y estandarizadas (normalización por n,
  # como en el resto de la estadística espacial); índice = promedio simple.
  pp <- pob_mun[pob_mun$anio %in% ANIOS_SESNSP_MUN, ]
  P <- as.numeric(tapply(pp$pob, pp$cvemun, sum)[as.character(G$cvemun)])
  for (k in DEL) {
    a <- s[filtros[[k]] & ANIO %in% ANIOS_SESNSP_MUN, .(e = sum(total)), by = .(mun = INEGI)]
    e <- a$e[match(G$cvemun, a$mun)]; e[is.na(e)] <- 0
    G[[paste0(k, "_tasa")]] <- bayes_empirico(e, P) * 1e5
    G[[paste0(k, "_z")]] <- zscore_pob(log1p(G[[paste0(k, "_tasa")]]))
    registrar(sprintf("  %-10s registros 2011-2017: %s", k, format(sum(e), big.mark = ",")))
  }
  G$v4 <- rowMeans(sf::st_drop_geometry(G)[, paste0(DEL, "_z")])
  registrar(sprintf("  Correlación del índice de cuatro delitos con el homicidio INEGI: nivel %+.2f, aumento %+.2f",
                    cor(G$v4, G$v_nivel, use = "complete.obs"), cor(G$v4, G$v_aumento, use = "complete.obs")))
  saveRDS(G, file.path(RUTAS$clean, "mapa_municipios.rds"))
}

# Comprobaciones de las medidas municipales ----
comprobar("Tasas del INEGI no negativas", all(inegi$pre >= 0 & inegi$post >= 0, na.rm = TRUE))
if (!is.null(M)) {
  comprobar("Medida SESNSP estandarizada en la muestra (media 0, d.e. 1)", abs(mean(M$Im)) < 1e-10 && abs(sd(M$Im) - 1) < 1e-10)
  comprobar("La desviación intraestatal tiene media cero dentro de cada entidad", max(abs(tapply(M$Dm, M$p19, mean))) < 1e-10)
  diagnostico("Encuestados de la muestra municipal con tasa del INEGI",
              sprintf("(%.1f%%)", 100 * mean(M$mun %in% inegi$cvemun[!is.na(inegi$post)])))
  diagnostico("Correlación entre la tasa del SESNSP 2011-2017 y la del INEGI 2007-2017 (log, encuestados)",
              sprintf("(%.2f)", cor(M$Im, log1p(inegi$post[match(M$mun, inegi$cvemun)]), use = "complete.obs")))
}
if (exists("G")) {
  cr <- po$e / po$p * 1e5; eb <- bayes_empirico(po$e, po$p) * 1e5; media <- sum(po$e, na.rm = TRUE) / sum(po$p, na.rm = TRUE) * 1e5
  ok <- !is.na(cr)
  comprobar("Bayes empírico: cada tasa suavizada queda entre la tasa cruda y la media nacional",
            all(eb[ok] >= pmin(cr[ok], media) - 1e-8 & eb[ok] <= pmax(cr[ok], media) + 1e-8))
  comprobar("Bayes empírico: el suavizado es mayor en municipios pequeños (correlación entre población y ajuste < 0)",
            cor(po$p[ok], abs(eb[ok] - cr[ok]) / pmax(abs(cr[ok] - media), 1e-9)) < 0)
  comprobar("Índice de cuatro delitos: cada componente con media 0 y d.e. poblacional 1",
            all(sapply(DEL, function(k) abs(mean(G[[paste0(k, "_z")]], na.rm = TRUE)) < 1e-8 &&
                         abs(sd_pob(G[[paste0(k, "_z")]]) - 1) < 1e-8)))
  diagnostico("Municipios del mapa sin homicidios registrados en 2007-2017", sprintf("(%d de %d)", sum(po$e == 0), nrow(G)))
}
escribir_log("05_insumos_municipales")
