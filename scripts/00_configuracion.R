# 00_configuracion.R — rutas, parámetros e interruptores del proyecto
#
# Todos los parámetros del análisis viven aquí, para que cualquier cambio de
# especificación (periodos, número de permutaciones, umbrales) se haga en un
# solo lugar y quede registrado. Todos los scripts cargan este archivo al
# empezar, y este archivo carga a su vez scripts/funciones/funciones.R.

# Opciones generales de R: sin conversión automática de texto a factores, sin
# notación científica en las salidas y advertencias mostradas en el momento.
options(stringsAsFactors = FALSE, scipen = 999, warn = 1)

# Rutas ----
# La raíz del proyecto es la carpeta que contiene el archivo .Rproj. Si está
# instalado el paquete 'here' se usa; si no, se sube desde el directorio de
# trabajo hasta encontrar el .Rproj. Así el código no depende de rutas
# absolutas de una computadora en particular.
raiz_proyecto <- function() {
  if (requireNamespace("here", quietly = TRUE)) return(here::here())
  d <- normalizePath(getwd())
  while (!any(grepl("\\.Rproj$", list.files(d))) && dirname(d) != d) d <- dirname(d)
  d
}
RAIZ <- raiz_proyecto()

# data/raw: fuentes originales, tal como se descargan.
# data/insumos: agregados de fuentes públicas que se distribuyen con el
#   proyecto (paneles de homicidios del INEGI).
# data/clean: bases intermedias que escriben los scripts de limpieza.
# output: tablas, figuras, registros (logs) y resultados de cada corrida.
RUTAS <- list(
  raw         = file.path(RAIZ, "data", "raw"),
  emovi       = file.path(RAIZ, "data", "raw", "emovi"),
  emovi_mun   = file.path(RAIZ, "data", "raw", "emovi_mun"),
  sesnsp      = file.path(RAIZ, "data", "raw", "sesnsp"),
  sesnsp_mun  = file.path(RAIZ, "data", "raw", "sesnsp_municipal"),
  conapo      = file.path(RAIZ, "data", "raw", "conapo"),
  conapo_mun  = file.path(RAIZ, "data", "raw", "conapo_municipal"),
  defunciones = file.path(RAIZ, "data", "raw", "defunciones"),
  geo         = file.path(RAIZ, "data", "raw", "geo"),
  insumos     = file.path(RAIZ, "data", "insumos"),
  clean       = file.path(RAIZ, "data", "clean"),
  tablas      = file.path(RAIZ, "output", "tablas"),
  figuras     = file.path(RAIZ, "output", "figuras"),
  logs        = file.path(RAIZ, "output", "logs"),
  resultados  = file.path(RAIZ, "output", "resultados")
)
# Las carpetas de salida se crean si no existen.
for (r_ in RUTAS[c("clean", "tablas", "figuras", "logs", "resultados")]) {
  dir.create(r_, showWarnings = FALSE, recursive = TRUE)
}

# Archivos de entrada con nombre fijo. Los demás insumos (población
# municipal, defunciones, PIB) se buscan por patrón dentro de su carpeta.
ARCHIVOS <- list(
  entrevistado = file.path(RUTAS$emovi, "entrevistado_2023.dta"),
  hogar        = file.path(RUTAS$emovi, "hogar_2023.dta"),
  llave_mun    = file.path(RUTAS$emovi_mun, "ESRU_mun_2.dta"),
  sesnsp_est   = file.path(RUTAS$sesnsp, "IDEFC_MAnterior.csv"),
  sesnsp_mun   = file.path(RUTAS$sesnsp_mun, "IDM_MAnterior_ago2024.csv"),
  conapo_est   = file.path(RUTAS$conapo, "00_Pob_Mitad_1950_2070.csv"),
  geo_zip      = file.path(RUTAS$geo, "mexico.zip")
)

# Disponibilidad de la encuesta ----
# ¿Están los microdatos de la ESRU-EMOVI 2023? El CEEY los distribuye a
# solicitud y no pueden publicarse. Sin ellos corre todo lo que sólo usa
# fuentes públicas: población, índices de violencia, homicidios del INEGI,
# conglomerados de trayectorias, estadística espacial de la violencia, PIB y
# las figuras que no dependen de la encuesta. Los resultados completos de la
# última corrida están en resultados_publicados/ para cotejar.
HAY_EMOVI <- file.exists(ARCHIVOS$entrevistado) && file.exists(ARCHIVOS$hogar)

# Parámetros ----
# Cambiar un valor aquí cambia todos los scripts que lo usan.
SEMILLA       <- 20261102  # semilla de todos los procedimientos aleatorios
N_PERM        <- 2000      # reasignaciones en la prueba de aleatorización estatal
N_PERM_ESP    <- 999       # permutaciones de la estadística espacial
N_SUBMUESTRAS <- 500       # submuestras para la estabilidad de los conglomerados
K_CONGLOM     <- 3         # número de conglomerados de trayectorias que se reporta
MIN_N_MOV     <- 5         # encuestados mínimos para estimar la movilidad de un municipio
SHARKEY       <- -1.57     # efecto en el percentil 25 en condados de EE. UU.
                           # (Sharkey y Torrats-Espinosa, 2017), referente de comparación
PERIODO_PRE   <- c(1990, 2006)   # violencia previa al repunte (defunciones INEGI)
PERIODO_POST  <- c(2007, 2017)   # periodo del repunte
ANIOS_SESNSP_MUN <- 2011:2017    # años de la serie municipal del SESNSP
N_PERM_BOSQUE <- 200       # reasignaciones de la prueba de permutación del bosque causal
                           # (cada una entrena 5 bosques; 0 = omitir la permutación)

# Interruptores ----
# Permiten omitir los módulos que necesitan paquetes adicionales o que tardan
# más. Un módulo omitido no altera los resultados de los demás.
EJECUTAR_CONGLOMERADOS <- TRUE   # requiere 'cluster' (y 'dbscan', opcional)
EJECUTAR_ESPACIAL      <- TRUE   # requiere 'sf' y 'spdep'
EJECUTAR_BOSQUE        <- TRUE   # requiere 'grf'; es el módulo más lento (del orden de una hora)

# Paquetes ----
# Paquetes indispensables para todo el proyecto. Los que sólo necesita un
# módulo (cluster, sf, spdep, grf) se piden en el script que los usa.
PAQUETES_REQUERIDOS <- c("haven", "jsonlite", "data.table", "readxl")
faltan_ <- PAQUETES_REQUERIDOS[!vapply(PAQUETES_REQUERIDOS, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltan_)) {
  stop("Instala primero: install.packages(c(", paste0('"', faltan_, '"', collapse = ", "), "))")
}

# Funciones comunes a todos los scripts.
source(file.path(RAIZ, "scripts", "funciones", "funciones.R"), encoding = "UTF-8")
