# 02_panel_sesnsp_estatal.R — índice estatal de violencia del crimen organizado
#
# Propósito
#   Construir la medida de exposición del diseño estatal. Se usan cuatro
#   delitos asociados al crimen organizado: homicidio doloso, extorsión,
#   secuestro y robo en carreteras con violencia. Los cuatro requieren una
#   organización capaz de sostener una amenaza sobre un territorio o una ruta;
#   el robo común, que es un delito de oportunidad, queda fuera.
#
# Construcción
#   1. Total anual por entidad = suma de los doce meses (serie del SESNSP con
#      la metodología anterior, 1997-2017: presuntos delitos registrados en
#      averiguaciones previas o carpetas de investigación iniciadas).
#   2. Tasa por 100 000 habitantes con la población de CONAPO.
#   3. Cada tasa se estandariza sobre todo el panel entidad-año, para que
#      ningún delito domine por su escala.
#   4. Índice = promedio simple de las cuatro tasas estandarizadas. El peso
#      igual evita estimar ponderaciones con solo 32 entidades.
#   5. Intensidad de la entidad, I(e) = promedio del índice en 2007-2017.
#   El robo en carreteras no tiene registro nacional antes de 2002: el archivo
#   trae ceros en 1997-2001. No afecta a I(e), que empieza en 2007.
#
# Salidas
#   data/clean/panel_sesnsp.rds          panel entidad-año con tasas e índice
#   data/clean/intensidad_estatal.rds    I(e) y la versión solo con homicidio
#   output/tablas/serie_nacional_delitos.csv   tasas nacionales (figura 1)

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("02. PANEL ESTATAL DE LOS CUATRO DELITOS (SESNSP, 1997-2017)")

# Lectura de la incidencia delictiva estatal ----
# El archivo trae un renglón por entidad, año, tipo y modalidad de delito, con
# una columna por mes. El total anual es la suma de los doce meses.
MESES <- c("ENERO", "FEBRERO", "MARZO", "ABRIL", "MAYO", "JUNIO", "JULIO", "AGOSTO",
           "SEPTIEMBRE", "OCTUBRE", "NOVIEMBRE", "DICIEMBRE")
DELITOS <- c("homicidio", "extorsion", "secuestro", "robo_carr")

s <- data.table::fread(ARCHIVOS$sesnsp_est, encoding = "Latin-1", showProgress = FALSE, colClasses = "character")
names(s)[1] <- "ANIO"                               # la columna original se llama "AÑO"
for (mm in MESES) s[[mm]] <- suppressWarnings(as.numeric(s[[mm]]))
s$total <- rowSums(as.matrix(s[, MESES, with = FALSE]), na.rm = TRUE)
s$ANIO <- as.integer(s$ANIO); s$INEGI <- as.integer(s$INEGI)

# Definición de cada delito con las categorías del SESNSP.
filtros <- list(
  homicidio = s$TIPO == "DOLOSOS" & s$MODALIDAD == "HOMICIDIOS",
  extorsion = s$TIPO == "EXTORSION",
  secuestro = s$TIPO == "SECUESTRO",
  robo_carr = s$MODALIDAD == "ROBO EN CARRETERAS" & s$TIPO == "CON VIOLENCIA"
)
for (k in DELITOS) if (!any(filtros[[k]])) stop("No se encontró el delito ", k, " en el archivo del SESNSP")

# Panel entidad-año ----
# Conteos por delito, tasas por 100 000 habitantes, tasas estandarizadas e
# índice (promedio simple de las cuatro tasas estandarizadas).
panel <- NULL
for (k in DELITOS) {
  a <- s[filtros[[k]], .(v = sum(total)), by = .(year = ANIO, cve = INEGI)]
  data.table::setnames(a, "v", k)
  panel <- if (is.null(panel)) a else merge(panel, a, by = c("year", "cve"), all = TRUE)
}
panel <- as.data.frame(panel)
pob_est <- readRDS(file.path(RUTAS$clean, "pob_estatal.rds"))
panel$pob <- pob_est$pob[match(paste(panel$cve, panel$year), paste(pob_est$cve, pob_est$anio))]
for (k in DELITOS) panel[[paste0(k, "_t")]] <- panel[[k]] / panel$pob * 1e5
for (k in DELITOS) panel[[paste0(k, "_z")]] <- zscore(panel[[paste0(k, "_t")]])
panel$indice <- rowMeans(panel[, paste0(DELITOS, "_z")], na.rm = TRUE)
panel <- panel[order(panel$cve, panel$year), ]
registrar(sprintf("  Panel: %d celdas entidad-año (%d entidades x %d años)", nrow(panel),
                  length(unique(panel$cve)), length(unique(panel$year))))
if (nrow(panel) != 32 * 21) registrar("  AVISO: el panel no está completo (se esperaban 672 celdas)")

# Intensidad de cada entidad ----
# I(e) = índice medio en 2007-2017. intens_hom es la alternativa que usa solo
# el homicidio doloso (tasa media estandarizada entre las 32 entidades).
v <- panel[panel$year >= 2007 & panel$year <= 2017, ]
intens <- tapply(v$indice, v$cve, mean)
intens <- data.frame(cve = as.integer(names(intens)), intens = as.numeric(intens))
ih <- tapply(v$homicidio_t, v$cve, mean)
intens$intens_hom <- as.numeric(zscore(ih))[match(intens$cve, as.integer(names(ih)))]
registrar(sprintf("  Intensidad 2007-2017: d.e. entre las 32 entidades = %.4f; máxima %s, mínima %s",
                  sd(intens$intens), intens$cve[which.max(intens$intens)], intens$cve[which.min(intens$intens)]))

# Serie nacional ----
# Tasa nacional = suma de delitos entre suma de población (figura 1).
nac <- aggregate(cbind(homicidio, extorsion, secuestro, robo_carr, pob) ~ year, data = panel, FUN = sum)
for (k in DELITOS) nac[[k]] <- nac[[k]] / nac$pob * 1e5
guardar_tabla(nac, "serie_nacional_delitos")
registrar("  Tasas nacionales por 100 000 habitantes, años seleccionados:")
print(round(nac[nac$year %in% c(1997, 2007, 2011, 2013, 2017), c("year", DELITOS)], 2), row.names = FALSE)
registrar(sprintf("  Año de la tasa nacional de homicidio más alta: %d", nac$year[which.max(nac$homicidio)]))

# Comprobaciones ----
# Las comprobaciones verifican la construcción; los diagnósticos describen
# cuánto se parecen los cuatro delitos entre sí (correlación y peso del primer
# componente principal), lo que justifica resumirlos en un solo índice.
comprobar("Panel completo: 32 entidades x 21 años, sin celdas repetidas",
          nrow(panel) == 32 * 21 && !any(duplicated(panel[, c("cve", "year")])))
comprobar("Población asignada a todas las celdas", all(!is.na(panel$pob)))
comprobar("Ningún conteo de delitos negativo", all(as.matrix(panel[, DELITOS]) >= 0, na.rm = TRUE))
comprobar("Cada tasa estandarizada tiene media 0 y d.e. 1 en el panel",
          all(abs(colMeans(panel[, paste0(DELITOS, "_z")], na.rm = TRUE)) < 1e-10) &&
            all(abs(apply(panel[, paste0(DELITOS, "_z")], 2, sd, na.rm = TRUE) - 1) < 1e-10))
anios_cero <- nac$year[nac$robo_carr == 0]
diagnostico("Años sin registro nacional de robo en carreteras (entran como cero en el índice)",
            sprintf("(%s)", if (length(anios_cero)) paste(range(anios_cero), collapse = "-") else "ninguno"))
cz <- cor(panel[panel$year >= 2002, paste0(DELITOS, "_z")])
diagnostico("Correlación media entre los cuatro delitos estandarizados, 2002-2017",
            sprintf("(%.2f; mínima %.2f)", mean(cz[upper.tri(cz)]), min(cz[upper.tri(cz)])))
pc <- prcomp(panel[panel$year >= 2002, paste0(DELITOS, "_z")])
diagnostico("Varianza que explica el primer componente principal de los cuatro delitos",
            sprintf("(%.0f%%; cargas %s)", 100 * pc$sdev[1]^2 / sum(pc$sdev^2),
                    paste(sprintf("%s %.2f", DELITOS, abs(pc$rotation[, 1])), collapse = ", ")))

# Salidas ----
saveRDS(panel, file.path(RUTAS$clean, "panel_sesnsp.rds"))
saveRDS(intens, file.path(RUTAS$clean, "intensidad_estatal.rds"))
escribir_log("02_panel_sesnsp_estatal")
