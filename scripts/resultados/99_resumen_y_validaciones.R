# =============================================================================
# 99_resumen_y_validaciones.R — reúne los resultados y las comprobaciones
# =============================================================================
# Propósito
#   1. Juntar los resultados de cada módulo en output/resultados.json, la
#      fuente de todas las cifras del artículo. Ninguna cifra del texto debe
#      escribirse a mano.
#   2. Revisar la consistencia ENTRE módulos: que dos scripts que estiman lo
#      mismo por caminos distintos lleguen al mismo número. Si no coinciden, hay
#      un error de programación, no un hallazgo.
#   3. Juntar en output/tablas/comprobaciones.csv las comprobaciones que hizo
#      cada script (propiedades que deben cumplirse por construcción y
#      diagnósticos estadísticos del método) y decir cuántas piden revisión.
#   4. Escribir un resumen de los resultados principales en
#      output/tablas/resumen_resultados.csv.
# =============================================================================
source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("99. RESUMEN Y COMPROBACIONES")

# ------------------------------------------------------------- 1. reunir
RR <- list()
for (f in list.files(RUTAS$resultados, pattern = "\\.rds$", full.names = TRUE)) {
  x <- readRDS(f)
  for (k in names(x)) RR[[k]] <- if (is.list(RR[[k]]) && is.list(x[[k]])) modifyList(RR[[k]], x[[k]]) else x[[k]]
}
jsonlite::write_json(RR, file.path(RAIZ, "output", "resultados.json"), auto_unbox = TRUE, digits = NA,
                     pretty = TRUE, null = "null", na = "null")
registrar(sprintf("  Módulos reunidos: %s", paste(names(RR), collapse = ", ")))

# ------------------------------------------- 2. consistencia entre módulos
titulo("CONSISTENCIA ENTRE MÓDULOS")
if (!is.null(RR$inegi$medidas) && !is.null(RR$principal)) {
  comprobar("El renglón SESNSP del cuadro de tres definiciones es el modelo estatal principal",
            abs(RR$inegi$medidas[["SESNSP cuatro delitos"]]$b3 - RR$principal[[1]]$b3) < 1e-10)
}
if (!is.null(RR$desenlaces_alternativos) && !is.null(RR$municipal_inegi)) {
  d1 <- RR$desenlaces_alternativos$mun_aumento$desenlaces[[1]]
  comprobar("El rango de activos dentro de la lista de desenlaces reproduce el diseño principal",
            abs(d1$b3 / 100 - RR$municipal_inegi$estimaciones$aum$b3) < 1e-8)
  d2 <- RR$desenlaces_alternativos$estatal$desenlaces[[1]]
  comprobar("El diseño estatal dentro de la lista de desenlaces reproduce el modelo estatal principal",
            abs(d2$b3 / 100 - RR$principal[[1]]$b3) < 1e-8)
}
if (!is.null(RR$terciles_origen) && !is.null(RR$municipal_inegi)) {
  comprobar("Las muestras municipales de los distintos módulos coinciden",
            RR$municipal_inegi$n == nrow(leer_limpio("muestra_municipal")))
}
if (!is.null(RR$espacial$derrames) && !is.null(RR$municipal_inegi)) {
  diagnostico("Diseño principal estimado en el módulo espacial (municipios del mapa) frente al módulo 14",
              sprintf("(b3 %.4f frente a %.4f)", RR$espacial$derrames$propio$terminos$D_aum$b3, RR$municipal_inegi$estimaciones$aum$b3))
}
if (!is.null(RR$revision_comentarios) && !is.null(RR$municipal_inegi)) {
  rc <- RR$revision_comentarios; e14 <- RR$municipal_inegi$estimaciones$aum
  comprobar("Las pruebas adicionales (script 24) parten del diseño principal del script 14",
            abs(rc$base$b3 - e14$b3) < 1e-8 && rc$base$n == RR$municipal_inegi$n,
            sprintf("(b3 %.6f frente a %.6f; n %d frente a %d)", rc$base$b3, e14$b3, rc$base$n, RR$municipal_inegi$n))
  comprobar("Los errores agrupados por entidad del script 24 coinciden con los del script 14",
            abs(rc$B2_entidad$se - e14$se_por_entidad) < 1e-8)
}
if (!is.null(RR$movilidad_absoluta) && !is.null(RR$principal)) {
  comprobar("El efecto en p25 está entre los efectos en p10 y p90 (el perfil es lineal en el percentil)",
            {e <- sapply(RR$movilidad_absoluta$por_percentil, `[[`, "efecto"); e[2] >= min(e[1], e[5]) && e[2] <= max(e[1], e[5])})
}

# ------------------------- 2b. cotejo con los resultados publicados
# resultados_publicados/ guarda la salida de la corrida completa (con los
# microdatos de la encuesta). Quien corre el paquete puede ver aquí qué cifras
# reproduce exactamente: todas, si tiene todas las bases; sólo las de fuentes
# públicas, si no. Con todas las bases y la misma semilla también coinciden
# las cantidades que dependen de sorteos (permutaciones, k-medias, LISA), salvo
# diferencias de plataforma o de versión de los paquetes. Sin la encuesta, los
# z de Moran por delito del script 17 cambian ligeramente (la semilla se fija
# una vez y se saltan los sorteos de la movilidad) y el número de municipios
# con movilidad sale en cero.
ref_arch <- file.path(RAIZ, "resultados_publicados", "resultados.json")
if (file.exists(ref_arch)) {
  titulo("COTEJO CON LOS RESULTADOS PUBLICADOS")
  aplanar <- function(x, p = "") {
    if (is.list(x)) {
      nm <- names(x); if (is.null(nm)) nm <- rep("", length(x)); nm[nm == ""] <- seq_along(x)[nm == ""]
      return(do.call(c, lapply(seq_along(x), function(i) aplanar(x[[i]], if (p == "") nm[i] else paste0(p, ".", nm[i])))))
    }
    if (is.numeric(x) && length(x) == 1 && !is.na(x)) return(setNames(as.numeric(x), p))
    if (is.numeric(x) && length(x) > 1) return(setNames(as.numeric(x), paste0(p, ".", seq_along(x))))
    NULL
  }
  act <- aplanar(jsonlite::fromJSON(file.path(RAIZ, "output", "resultados.json"), simplifyVector = FALSE))
  ref <- aplanar(jsonlite::fromJSON(ref_arch, simplifyVector = FALSE))
  comunes <- intersect(names(act), names(ref))
  igual <- abs(act[comunes] - ref[comunes]) <= 1e-6 * pmax(1, abs(ref[comunes]))
  modulo <- sub("\\..*$", "", comunes)
  tab <- data.frame(modulo = names(tapply(igual, modulo, length)), cifras = as.integer(tapply(igual, modulo, length)),
                    coinciden = as.integer(tapply(igual, modulo, sum)))
  for (i in seq_len(nrow(tab))) registrar(sprintf("  %-28s %4d de %4d", tab$modulo[i], tab$coinciden[i], tab$cifras[i]))
  diagnostico("Cifras que coinciden con los resultados publicados",
              sprintf("(%d de %d comparables; %d cifras publicadas no se calcularon en esta corrida)",
                      sum(igual), length(igual), length(setdiff(names(ref), names(act)))))
  dif <- comunes[!igual]
  if (length(dif)) guardar_tabla(data.frame(cifra = dif, esta_corrida = act[dif], publicada = ref[dif]), "cotejo_diferencias")
}

# --------------------------------------- 3. juntar todas las comprobaciones
escribir_log("99_resumen_y_validaciones")       # guarda las comprobaciones de este script
arch <- list.files(file.path(RUTAS$logs, "comprobaciones"), pattern = "\\.csv$", full.names = TRUE)
CP <- do.call(rbind, lapply(arch, read.csv))
guardar_tabla(CP, "comprobaciones")
titulo("RESUMEN DE COMPROBACIONES")
print(table(CP$script, CP$resultado))
rev <- CP[CP$resultado == "revisar", ]
registrar(sprintf("\n  Comprobaciones: %d pasan, %d por revisar, %d diagnósticos informativos",
                  sum(CP$resultado == "pasa"), nrow(rev), sum(CP$resultado == "informativo")))
if (nrow(rev)) { registrar("  Por revisar:"); for (i in seq_len(nrow(rev))) registrar("   - ", rev$script[i], ": ", rev$comprobacion[i], " ", rev$detalle[i]) }

# ------------------------------------------------- 4. resumen de resultados
fila <- function(etq, x, b = "b3", se = "se") if (!is.null(x)) data.frame(resultado = etq, estimacion = x[[b]], ee = x[[se]]) else NULL
res <- rbind(
  fila("Estatal: b3 (cambio de la pendiente por d.e. de intensidad)", RR$principal[[1]]),
  fila("Estatal: efecto en el percentil 25 (puntos de rango)", RR$movilidad_absoluta$por_percentil[[2]], "efecto", "se"),
  fila("Municipal INEGI, aumento: b3", RR$municipal_inegi$estimaciones$aum),
  fila("Municipal INEGI, aumento: efecto en p25", RR$municipal_inegi$estimaciones$aum, "p25", "se_p25"),
  fila("Municipal INEGI, nivel: b3", RR$municipal_inegi$estimaciones$niv),
  fila("Municipal SESNSP, tasa: b3", RR$municipal_inegi$estimaciones$ses),
  fila("Placebo con violencia 1990-2006: efecto en p25", RR$municipal_inegi$estimaciones$placebo_pre, "p25", "se_p25"))
if (!is.null(res)) {
  res$ic_bajo <- res$estimacion - 1.96 * res$ee; res$ic_alto <- res$estimacion + 1.96 * res$ee
  guardar_tabla(res, "resumen_resultados")
  print(res, digits = 3, row.names = FALSE)
}
escribir_log("99_resumen_y_validaciones")
