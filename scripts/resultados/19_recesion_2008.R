# 19_recesion_2008.R — ¿la dosis de violencia confunde el efecto de la
#                      recesión de 2008-2009?
#
# Propósito
#   Las cohortes expuestas a la violencia también vivieron, en la misma
#   ventana, la recesión de 2008-2009, que golpeó más a las entidades
#   manufactureras y exportadoras del norte, varias de ellas también muy
#   violentas. Si la caída del PIB de la entidad afectó la movilidad y está
#   correlacionada con la intensidad de la violencia, b3 mezclaría los dos
#   choques. Aquí se mide la recesión con el PIB estatal y se agrega como
#   control.
#
# Medición
#   Choque de la entidad: -[log PIB(2009) - log PIB(2007)], PIB a precios de
#   mercado en millones de pesos de 2018 (INEGI, PIBE base 2018). Positivo =
#   mayor contracción.
#   Exposición de cada cohorte: psi(c) = fracción de los años 2008 y 2009 que
#   cayeron entre sus 10 y 18 años (de 0 a 2/9).
#   Dosis de recesión = choque x psi.
#
# Especificaciones (todas con los efectos fijos del diseño estatal)
#   (1) sin control; (2) + dosis de recesión; (3) + dosis de recesión x rango
#   de origen (la recesión también puede cambiar la pendiente); (4) choque x
#   cada cohorte y x cada cohorte x rango: absorbe cualquier patrón de la
#   recesión por generación, no sólo el de la ventana 10-18.
#   Si b3 se mueve poco entre (1) y (4), la recesión no explica el resultado.
#
# Correspondencia con el artículo: sección 4.5 y anexo A.2.
# Salida: output/resultados/recesion.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("19. RECESIÓN DE 2008-2009 Y DOSIS DE VIOLENCIA")

# A. Choque de la recesión por entidad ----
# Lectura del PIB estatal del INEGI. Cada renglón del archivo describe una
# serie en la columna 'Descriptores'; se conservan las del PIB a precios de
# mercado de 2018 y se identifica la entidad por su nombre.
archivo_pib <- list.files(file.path(RUTAS$raw, "pib"), pattern = "pibe.*\\.csv$", full.names = TRUE)[1]
if (is.na(archivo_pib)) stop("Falta el PIB por entidad del INEGI en data/raw/pib (ver INSTRUCCIONES_DATOS.md)")

NOMBRES_ENT <- c("Aguascalientes", "Baja California", "Baja California Sur", "Campeche", "Coahuila de Zaragoza",
                 "Colima", "Chiapas", "Chihuahua", "Ciudad de México", "Durango", "Guanajuato", "Guerrero",
                 "Hidalgo", "Jalisco", "México", "Michoacán de Ocampo", "Morelos", "Nayarit", "Nuevo León",
                 "Oaxaca", "Puebla", "Querétaro", "Quintana Roo", "San Luis Potosí", "Sinaloa", "Sonora",
                 "Tabasco", "Tamaulipas", "Tlaxcala", "Veracruz de Ignacio de la Llave", "Yucatán", "Zacatecas")
raw <- read.csv(archivo_pib, fileEncoding = "UTF-8-BOM", check.names = FALSE, stringsAsFactors = FALSE)
raw <- raw[grepl("PIBPM", raw$Descriptores) & grepl("precios de 2018", raw$Descriptores), ]
etiq <- gsub("<[^>]*>", "", sapply(strsplit(raw$Descriptores, "\\|"), function(x) trimws(x[length(x)])))
raw$cve <- match(normalizar_nombre(etiq), normalizar_nombre(NOMBRES_ENT))
raw <- raw[!is.na(raw$cve), ]
col_anio <- grep("^[0-9]{4}", names(raw), value = TRUE)
P <- as.matrix(sapply(col_anio, function(cc) suppressWarnings(as.numeric(raw[[cc]]))))
rownames(P) <- raw$cve; colnames(P) <- substr(col_anio, 1, 4)
P <- P[!duplicated(rownames(P)), , drop = FALSE]
P <- P[order(as.integer(rownames(P))), , drop = FALSE]
comprobar("PIB a precios constantes para las 32 entidades en 2007 y 2009",
          nrow(P) == 32 && all(P[, c("2007", "2009")] > 0, na.rm = FALSE))
# El total nacional del mismo archivo sirve para comprobar la lectura.
nac_pib <- read.csv(archivo_pib, fileEncoding = "UTF-8-BOM", check.names = FALSE, stringsAsFactors = FALSE)
nac_pib <- nac_pib[grepl("PIBPM", nac_pib$Descriptores) & grepl("precios de 2018", nac_pib$Descriptores) &
                     grepl("Estados Unidos Mexicanos", nac_pib$Descriptores), ]
if (nrow(nac_pib)) {
  tot <- suppressWarnings(as.numeric(nac_pib[1, col_anio]))
  comprobar("La suma de las entidades reproduce el PIB nacional (diferencia < 0.5% en cada año)",
            max(abs(colSums(P) / tot - 1)) < 0.005, sprintf("(diferencia máxima %.3f%%)", 100 * max(abs(colSums(P) / tot - 1))))
}

choque <- -(log(P[, "2009"]) - log(P[, "2007"]))
registrar(sprintf("  Caída del PIB 2007-2009: nacional %.1f%%; por entidad (log x 100) de %+.1f a %+.1f",
                  100 * (1 - sum(P[, "2009"]) / sum(P[, "2007"])), 100 * min(choque), 100 * max(choque)))
ord <- sort(choque, decreasing = TRUE)
registrar("  Mayores contracciones: ", paste(sprintf("%s %.1f%%", ABREV_ENT[as.integer(names(ord)[1:6])], 100 * ord[1:6]), collapse = ", "))

intens <- leer_limpio("intensidad_estatal")
r_cv <- cor(choque[as.character(intens$cve)], intens$intens)
registrar(sprintf("  Correlación entre la contracción y la intensidad de violencia, 32 entidades: %+.3f", r_cv))

# Exposición individual a la recesión ----
# Estimaciones con la encuesta (ESRU-EMOVI).
EST <- list(); exp_rec <- NA; corr_dos <- NA
if (HAY_EMOVI) {
M <- leer_limpio("muestra_estatal")
M$choque <- unname(choque[as.character(M$p19)])
M$psi <- fraccion_ventana(M$nac, 10, 18, 2008, 2009)
M$dosis_rec <- M$choque * M$psi
M <- M[!is.na(M$dosis_rec), ]
K <- escala_intensidad(M); PEND <- pendiente(M$r_ori, M$r_des, M$factor)
comprobar("La exposición a la recesión está entre 0 y 2/9 y es cero para quien tenía más de 18 en 2008",
          all(M$psi >= 0 & M$psi <= 2 / 9 + 1e-12) && all(M$psi[M$nac < 1990] == 0))
registrar(sprintf("  Con alguna exposición a la recesión: %.1f%%; correlación entre las dos dosis: %+.3f",
                  100 * mean(M$psi > 0), cor(M$dosis, M$dosis_rec)))

# estimar(): triple diferencia estatal con las columnas 'extra' como control;
# b3 por d.e. de intensidad.
estimar <- function(extra, etq) {
  m <- ddd_estatal(M, extra = extra)
  b <- m$coef[["b3"]] * K; se <- m$se[["b3"]] * K
  registrar(sprintf("  %-48s b3 %+.4f (%.4f)  t %+.2f  EMD %.1f%%", etq, b, se, b / se, 100 * 2.8 * se / PEND))
  list(etiq = etq, b3 = b, se = se, t = b / se, emd_pct = 2.8 * se / PEND)
}

# B. Triple diferencia con controles de recesión ----
titulo("B. TRIPLE DIFERENCIA CON CONTROLES DE RECESIÓN")
C <- dummies(as.integer(M$nac), "c_")
EST <- list(
  estimar(NULL, "Sin control de recesión"),
  estimar(cbind(rec = M$dosis_rec), "+ dosis de recesión"),
  estimar(cbind(rec = M$dosis_rec, rec_r = M$dosis_rec * M$r_ori), "+ dosis de recesión x rango de origen"),
  estimar(cbind(`colnames<-`(C * M$choque, paste0("gc_", colnames(C))),
                `colnames<-`(C * (M$choque * M$r_ori), paste0("gcr_", colnames(C)))),
          "+ caída del PIB x cohorte x rango (saturado)"))
exp_rec <- mean(M$psi > 0); corr_dos <- cor(M$dosis, M$dosis_rec)
}

# Salidas ----
if (length(EST)) guardar_tabla(filas_a_df(EST), "tf_recesion")
guardar_tabla(data.frame(cve = as.integer(names(choque)), entidad = ABREV_ENT[as.integer(names(choque))], choque = choque),
              "recesion_choque_entidad")
R <- list(recesion = list(choque_por_entidad = as.list(choque), corr_choque_violencia = r_cv,
                          share_expuesto = exp_rec, corr_dosis = corr_dos, estimaciones = EST))
guardar_resultado("recesion", R)
escribir_log("19_recesion_2008")
