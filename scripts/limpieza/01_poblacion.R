# 01_poblacion.R — denominadores de población (CONAPO)
#
# Propósito
#   Toda tasa del proyecto (delitos y homicidios por cada 100 000 habitantes)
#   necesita la población a mitad de año. Se usa CONAPO porque concilia los
#   censos con las estadísticas vitales y cubre todos los años del análisis con
#   una sola metodología. Interpolar entre censos obligaría a extrapolar hacia
#   los noventa con el crecimiento de la década siguiente, lo que distorsiona
#   los niveles de los primeros años y la comparación entre entidades que
#   crecieron a ritmos distintos.
#
#   Fuente principal: la reconstrucción y proyecciones de la población de los
#   municipios de México 1990-2040 (CONAPO, 2024), que trae para cada
#   municipio y año la población municipal (POB_MIT_MUN) y la de su entidad
#   (POB_MIT_ENT). Usar la misma fuente en el diseño estatal y en el municipal
#   garantiza que ambos tengan el mismo denominador.
#   Respaldo para la población estatal: la conciliación demográfica estatal
#   1950-2070 (00_Pob_Mitad_1950_2070.csv), que se usa solo para años fuera de
#   1990-2040 o si falta el archivo municipal.
#
# Insumos
#   data/raw/conapo_municipal/** : archivo nacional (República Mexicana) de
#       indicadores demográficos por municipio, en Excel o CSV
#   data/raw/conapo/00_Pob_Mitad_1950_2070.csv
#
# Salidas (data/clean)
#   pob_estatal.rds             entidad x año
#   pob_municipal_anual.rds     municipio x año, 1990-2040
#   pob_municipal_2011_2017.rds promedio 2011-2017, denominador del SESNSP municipal

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("01. POBLACIÓN A MITAD DE AÑO (CONAPO)")

# Lectura del archivo municipal ----
# Acepta Excel o CSV. Identifica las columnas por nombre (clave de municipio,
# año y población a mitad de año) para no depender del orden de las columnas
# ni de pequeños cambios en los encabezados entre versiones de CONAPO.
leer_tabla <- function(f) {
  if (grepl("\\.xlsx?$", f, ignore.case = TRUE)) {
    if (!requireNamespace("readxl", quietly = TRUE)) stop("Instala el paquete 'readxl' para leer ", basename(f))
    as.data.frame(readxl::read_excel(f, guess_max = 10000))
  } else {
    as.data.frame(data.table::fread(f, encoding = "Latin-1", showProgress = FALSE))
  }
}
columna_anio <- function(nm) which(nm %in% c("ANO", "ANIO", "YEAR") | grepl("^A.{1,2}O$", nm))[1]
leer_conapo_municipal <- function(f) {
  x <- leer_tabla(f)
  nm <- toupper(trimws(names(x)))
  c_clave <- which(nm %in% c("CLAVE", "CVE_MUN", "CVEGEO", "CLAVE_MUN"))[1]
  c_anio <- columna_anio(nm)
  if (is.na(c_clave) || is.na(c_anio)) return(NULL)
  out <- data.frame(cvemun = suppressWarnings(as.integer(x[[c_clave]])),
                    anio = suppressWarnings(as.integer(x[[c_anio]])))
  # Archivo de indicadores: ya trae la población municipal y la de su entidad
  # en un renglón por municipio y año. Otros formatos traen la población
  # desagregada (por sexo o edad) y se suman por municipio y año.
  if ("POB_MIT_MUN" %in% nm) {
    out$pob <- as.numeric(x[[which(nm == "POB_MIT_MUN")[1]]])
    if ("POB_MIT_ENT" %in% nm) out$pob_ent <- as.numeric(x[[which(nm == "POB_MIT_ENT")[1]]])
    out <- unique(out)
  } else {
    c_pob <- which(nm %in% c("POBLACION", "POB_TOTAL", "POBTOT", "POB"))[1]
    if (is.na(c_pob)) return(NULL)
    out$pob <- as.numeric(x[[c_pob]])
    out <- aggregate(pob ~ cvemun + anio, data = out, FUN = sum)
  }
  # Claves municipales válidas: entidad x 1000 + municipio (1001 a 32999).
  out[!is.na(out$cvemun) & out$cvemun >= 1001 & out$cvemun <= 32999 & !is.na(out$anio), ]
}
arch <- list.files(RUTAS$conapo_mun, pattern = "\\.(csv|xlsx?)$", full.names = TRUE, recursive = TRUE, ignore.case = TRUE)
arch <- arch[!grepl("descriptor|^~", basename(arch), ignore.case = TRUE)]
arch <- arch[order(!grepl("indicador", basename(arch), ignore.case = TRUE))]   # primero el de indicadores
# Se usa el primer archivo que se pueda leer y que empiece a más tardar en el
# primer año del periodo previo al repunte (1990).
pob_mun <- NULL
for (f in arch) {
  pob_mun <- tryCatch(leer_conapo_municipal(f), error = function(e) { registrar("  No se pudo leer ", basename(f), ": ", conditionMessage(e)); NULL })
  if (!is.null(pob_mun) && nrow(pob_mun) > 0 && min(pob_mun$anio) <= PERIODO_PRE[1]) {
    registrar("  Población municipal leída de ", basename(f)); break
  }
  pob_mun <- NULL
}

# Población estatal ----
# Dentro de 1990-2040 se usa la población de la entidad que viene en el
# archivo municipal (POB_MIT_ENT); fuera de ese periodo, la conciliación
# estatal. Así el denominador estatal y el municipal salen de la misma fuente.
p <- data.table::fread(ARCHIVOS$conapo_est, encoding = "UTF-8", showProgress = FALSE)
p <- p[CVE_GEO >= 1 & CVE_GEO <= 32]
pob_conc <- as.data.frame(p[, .(pob = sum(as.numeric(POBLACION))), by = .(cve = as.integer(CVE_GEO), anio = as.integer(ANIO))])
if (!is.null(pob_mun) && "pob_ent" %in% names(pob_mun)) {
  pe <- unique(data.frame(cve = pob_mun$cvemun %/% 1000, anio = pob_mun$anio, pob = pob_mun$pob_ent))
  pob_est <- rbind(pe, pob_conc[!(paste(pob_conc$cve, pob_conc$anio) %in% paste(pe$cve, pe$anio)), ])
  registrar("  Población estatal: POB_MIT_ENT de la reconstrucción municipal (1990-2040) y conciliación estatal fuera de ese periodo")
} else {
  pob_est <- pob_conc
  registrar("  Población estatal: conciliación demográfica estatal 1950-2070")
}
pob_est <- pob_est[order(pob_est$cve, pob_est$anio), ]
saveRDS(pob_est, file.path(RUTAS$clean, "pob_estatal.rds"))

# Comprobaciones de la serie estatal
comprobar("Una sola población por entidad y año", !any(duplicated(pob_est[, c("cve", "anio")])))
comprobar("Población estatal positiva en 1997-2017", all(pob_est$pob[pob_est$anio %in% 1997:2017] > 0))
comprobar("Las 32 entidades tienen población en cada año 1990-2017",
          all(table(pob_est$cve[pob_est$anio %in% 1990:2017]) == 28))
# Las dos fuentes estatales de CONAPO deben describir la misma población
m <- merge(pob_est, pob_conc, by = c("cve", "anio"), suffixes = c("", "_conc"))
m <- m[m$anio %in% 1990:2017, ]
diagnostico("Diferencia entre las dos series estatales de CONAPO, 1990-2017",
            sprintf("(máxima %.2f%%, mediana %.2f%%)", 100 * max(abs(m$pob / m$pob_conc - 1)), 100 * median(abs(m$pob / m$pob_conc - 1))))

# Población municipal ----
# Además del panel anual se guarda el promedio 2011-2017, que es el
# denominador de las tasas municipales del SESNSP (script 05).
if (is.null(pob_mun)) {
  registrar("  AVISO: no se encontró la población municipal de CONAPO 1990-2040 en data/raw/conapo_municipal.")
  registrar("  Los módulos municipales no podrán correr. Ver INSTRUCCIONES_DATOS.md.")
} else {
  pob_mun <- pob_mun[, c("cvemun", "anio", "pob")]
  registrar(sprintf("  Población municipal: %d municipios, %d-%d", length(unique(pob_mun$cvemun)),
                    min(pob_mun$anio), max(pob_mun$anio)))
  saveRDS(pob_mun, file.path(RUTAS$clean, "pob_municipal_anual.rds"))
  pm <- pob_mun[pob_mun$anio %in% ANIOS_SESNSP_MUN, ]
  saveRDS(aggregate(pob ~ cvemun, data = pm, FUN = mean), file.path(RUTAS$clean, "pob_municipal_2011_2017.rds"))

  comprobar("Una sola población por municipio y año", !any(duplicated(pob_mun[, c("cvemun", "anio")])))
  comprobar("Panel municipal balanceado (todos los municipios en todos los años)",
            length(unique(table(pob_mun$cvemun))) == 1)
  comprobar("Población municipal positiva", all(pob_mun$pob > 0))
  tot <- aggregate(pob ~ cve + anio, data = transform(pob_mun, cve = cvemun %/% 1000), FUN = sum)
  tm <- merge(tot, pob_est, by = c("cve", "anio"), suffixes = c("_mun", "_est"))
  tm <- tm[tm$anio %in% 1990:2017, ]
  dif <- max(abs(tm$pob_mun / tm$pob_est - 1))
  comprobar("La suma de los municipios reproduce la población de cada entidad (diferencia < 0.5%)", dif < 0.005,
            sprintf("(diferencia máxima %.3f%%)", 100 * dif))
}
escribir_log("01_poblacion")
