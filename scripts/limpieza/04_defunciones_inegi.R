# 04_defunciones_inegi.R — homicidios por municipio y año a partir de las
#                          actas de defunción del INEGI, 1990-2020
#
# Propósito
#   El diseño principal mide la violencia municipal con defunciones por
#   homicidio y no con denuncias, por tres razones:
#     * un acta de defunción no depende de que alguien denuncie, de modo que
#       se subregistra mucho menos que un delito;
#     * cuenta víctimas, no expedientes;
#     * la serie municipal empieza en 1990, diecisiete años antes del repunte,
#       lo que permite separar al municipio que SE VOLVIÓ violento del que
#       siempre lo fue, y construir un placebo con la violencia previa.
#
# Reglas de clasificación
#   * Homicidio: PRESUNTO = 2, la clasificación del propio INEGI, que es
#     consistente a través del cambio de CIE-9 a CIE-10 en 1998.
#   * Año de OCURRENCIA, no de registro. Una muerte de diciembre puede
#     registrarse al año siguiente, así que se recorren todos los archivos y
#     se agrupa por ANIO_OCUR. Ese campo viene con dos dígitos hasta 1997
#     (80-98 son años válidos; 99 es "no especificado") y con cuatro desde 1998
#     (9999 es "no especificado"). Un filtro que supusiera cuatro dígitos
#     perdería todos los homicidios de los noventa.
#   * Municipio = entidad x 1000 + municipio, con municipio entre 1 y 570
#     (los códigos mayores son "no especificado").
#   * Hombres de 15 a 39 años: SEXO = 1 y EDAD entre 4015 y 4039 (el 4 inicial
#     indica que la edad está en años cumplidos). Es la firma demográfica de la
#     violencia criminal y se usa como medida alternativa.
#
# Insumo:  data/raw/defunciones/**/DEFUNxx.dbf (estadísticas de defunciones
#          generales del INEGI, un archivo por año de registro)
# Salida:  data/clean/defunciones_homicidio.rds, una lista de seis paneles
#          (entidad y municipio, de ocurrencia y de residencia, y hombres de 15
#          a 39 por entidad y por municipio), más output/tablas/
#          homicidios_nacionales_inegi.csv para cotejar con las cifras
#          publicadas por el INEGI.
#          Los mismos seis paneles se escriben en CSV en data/insumos/
#          defunciones/. Son conteos agregados de una fuente pública y se
#          distribuyen con el paquete: sin los 1.9 GB de microdatos, el script
#          parte de ellos y todo lo demás corre igual.
#
# Para no releer 1.9 GB en cada corrida, el resultado se guarda y no se
# recalcula mientras los archivos DBF no cambien.

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("04. HOMICIDIOS EN LAS ACTAS DE DEFUNCIÓN DEL INEGI")

# Archivos de entrada y salida ----
salida <- file.path(RUTAS$clean, "defunciones_homicidio.rds")
arch <- list.files(RUTAS$defunciones, pattern = "^defun.*\\.dbf$", recursive = TRUE,
                   full.names = TRUE, ignore.case = TRUE)
arch <- arch[!duplicated(tolower(basename(arch)))]
arch <- arch[order(tolower(basename(arch)))]
PANELES <- c("entidad_ocurrencia", "entidad_residencia", "municipio_ocurrencia", "municipio_residencia",
             "entidad_hombres_15_39", "municipio_hombres_15_39")
dir_ins <- file.path(RUTAS$insumos, "defunciones")
csv_ins <- file.path(dir_ins, paste0("homicidios_", PANELES, ".csv"))

# Tres casos: (1) no hay microdatos: se parte de los paneles agregados que se
# distribuyen con el proyecto; (2) hay microdatos y los paneles ya están al
# día: no se recalculan; (3) hay microdatos nuevos: se leen y se agregan.
if (length(arch) == 0) {
  if (!all(file.exists(csv_ins))) stop("No hay archivos DEFUNxx.dbf en data/raw/defunciones ni paneles en data/insumos/defunciones. Ver INSTRUCCIONES_DATOS.md")
  registrar("  Sin los microdatos de defunciones: se usan los paneles agregados de data/insumos/defunciones")
  registrar("  (conteos de presuntos homicidios por año de ocurrencia que este mismo script escribe al leer los DBF).")
  saveRDS(setNames(lapply(csv_ins, read.csv), PANELES), salida)
} else if (file.exists(salida) && file.mtime(salida) > max(file.mtime(arch))) {
  registrar(sprintf("  Archivos de defunciones encontrados: %d", length(arch)))
  registrar("  Los paneles ya existen y están al día; no se recalculan.")
} else {
  # Lectura de los microdatos, un archivo por año de registro. De cada
  # archivo se conservan solo los homicidios (PRESUNTO = 2) y se recodifican
  # el año de ocurrencia, las claves de entidad y municipio y la edad.
  CAMPOS <- c("PRESUNTO", "ENT_OCURR", "MUN_OCURR", "ENT_RESID", "MUN_RESID", "ANIO_OCUR", "SEXO", "EDAD")
  partes <- list()
  for (f in arch) {
    d <- leer_dbf_enteros(f, CAMPOS)
    h <- !is.na(d$PRESUNTO) & d$PRESUNTO == 2
    a <- d$ANIO_OCUR[h]; nd <- d$ANIO_OCUR_digitos[h]
    anio <- ifelse(!is.na(a) & nd <= 2 & a >= 80 & a <= 98, 1900 + a,
                   ifelse(!is.na(a) & nd > 2 & a >= 1979 & a <= 2021, a, NA))
    eo <- d$ENT_OCURR[h]; er <- d$ENT_RESID[h]; mo <- d$MUN_OCURR[h]; mr <- d$MUN_RESID[h]
    eo[!(eo %in% 1:32)] <- NA; er[!(er %in% 1:32)] <- NA
    mo <- ifelse(!is.na(eo) & !is.na(mo) & mo >= 1 & mo <= 570, eo * 1000 + mo, NA)
    mr <- ifelse(!is.na(er) & !is.na(mr) & mr >= 1 & mr <= 570, er * 1000 + mr, NA)
    # EDAD: 4xxx = edad en años cumplidos; los códigos menores a 4000
    # corresponden a edades en horas, días o meses (menores de un año).
    ed <- d$EDAD[h]; ed <- ifelse(!is.na(ed) & ed >= 4001 & ed <= 4120, ed - 4000, ifelse(!is.na(ed) & ed < 4000, 0, NA))
    joven <- !is.na(d$SEXO[h]) & d$SEXO[h] == 1 & !is.na(ed) & ed >= 15 & ed <= 39
    ok <- !is.na(anio)
    partes[[f]] <- data.table::data.table(anio = anio[ok], eo = eo[ok], er = er[ok], mo = mo[ok], mr = mr[ok], joven = joven[ok])
    registrar(sprintf("  %-14s %9s registros  %7s homicidios", basename(f), format(d$n_registros, big.mark = ","),
                      format(sum(ok), big.mark = ",")))
    rm(d); gc(verbose = FALSE)
  }
  # Paneles de conteos: cuenta() cuenta homicidios por unidad geográfica y
  # año de ocurrencia, opcionalmente solo para un subconjunto (hombres de 15
  # a 39 años).
  A <- data.table::rbindlist(partes)
  cuenta <- function(col, filtro, nombre) {
    x <- A[filtro & !is.na(A[[col]]), .(homicidios = .N), by = c(col, "anio")]
    data.table::setnames(x, col, nombre)
    as.data.frame(x[order(get(nombre), anio)])
  }
  paneles <- list(
    entidad_ocurrencia   = cuenta("eo", TRUE, "cve"),
    entidad_residencia   = cuenta("er", TRUE, "cve"),
    municipio_ocurrencia = cuenta("mo", TRUE, "cvemun"),
    municipio_residencia = cuenta("mr", TRUE, "cvemun"),
    entidad_hombres_15_39   = cuenta("eo", A$joven, "cve"),
    municipio_hombres_15_39 = cuenta("mo", A$joven, "cvemun"))
  saveRDS(paneles, salida)
}
# Los paneles se escriben también en CSV en data/insumos/defunciones, que es
# lo que se distribuye con el proyecto.
paneles <- readRDS(salida)
if (length(arch) > 0) {
  dir.create(dir_ins, showWarnings = FALSE, recursive = TRUE)
  for (k in PANELES) write.csv(paneles[[k]], file.path(dir_ins, paste0("homicidios_", k, ".csv")), row.names = FALSE)
}

# Serie nacional y comprobaciones ----
nac <- aggregate(homicidios ~ anio, data = paneles$entidad_ocurrencia, FUN = sum)
nac <- nac[nac$anio >= 1990 & nac$anio <= 2020, ]
guardar_tabla(nac, "homicidios_nacionales_inegi")
registrar("  Homicidios por año de ocurrencia (cotejar con las cifras publicadas por el INEGI):")
registrar("  ", paste(sprintf("%d: %s", nac$anio, format(nac$homicidios, big.mark = ",")), collapse = "; "))
registrar("  El último año está incompleto: faltan las defunciones que se registrarán después.")
comprobar("Homicidios para cada año de ocurrencia 1990-2020", all(1990:2020 %in% nac$anio))
cambio <- nac$homicidios[-1] / nac$homicidios[-nrow(nac)]
comprobar("Sin saltos de codificación: ningún año cambia más de 2 veces respecto del anterior (1990-2019)",
          all(cambio[nac$anio[-1] <= 2019] > 0.5 & cambio[nac$anio[-1] <= 2019] < 2),
          sprintf("(cambio anual entre %.2f y %.2f)", min(cambio), max(cambio)))
mun <- aggregate(homicidios ~ anio, data = paneles$municipio_ocurrencia, FUN = sum)
sm <- merge(nac, mun, by = "anio", suffixes = c("_ent", "_mun"))
comprobar("Los homicidios con municipio válido nunca superan a los de su entidad", all(sm$homicidios_mun <= sm$homicidios_ent))
diagnostico("Homicidios sin municipio de ocurrencia identificable, 1990-2017",
            sprintf("(%.1f%%)", 100 * (1 - sum(sm$homicidios_mun[sm$anio <= 2017]) / sum(sm$homicidios_ent[sm$anio <= 2017]))))
res <- aggregate(homicidios ~ anio, data = paneles$entidad_residencia, FUN = sum)
rr <- merge(nac, res, by = "anio", suffixes = c("_oc", "_res"))
diagnostico("Homicidios con entidad de residencia válida respecto de los de ocurrencia, 1990-2017",
            sprintf("(%.1f%%)", 100 * sum(rr$homicidios_res[rr$anio <= 2017]) / sum(rr$homicidios_oc[rr$anio <= 2017])))
jh <- aggregate(homicidios ~ anio, data = paneles$entidad_hombres_15_39, FUN = sum)
diagnostico("Proporción de homicidios de hombres de 15 a 39 años, 1990-2017",
            sprintf("(%.1f%%)", 100 * sum(jh$homicidios[jh$anio <= 2017]) / sum(nac$homicidios[nac$anio <= 2017])))
escribir_log("04_defunciones_inegi")
