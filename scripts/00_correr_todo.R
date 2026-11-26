
# 00_correr_todo.R — corre el proyecto completo, de los datos crudos al
#                    archivo de resultados

# Uso: abre el archivo .Rproj de la carpeta en RStudio y ejecuta
#        source("scripts/00_correr_todo.R")
#
# Orden:
#   limpieza/   01 población · 02 índice estatal de violencia · 03 encuesta,
#               rangos y dosis · 04 homicidios en las actas de defunción ·
#               05 muestra y medidas municipales
#   resultados/ 10 diseño estatal · 11 municipal SESNSP (conteos y tasas) ·
#               12 conglomerados · 13 tres definiciones del tratamiento ·
#               14 DISEÑO PRINCIPAL municipal INEGI · 15 mecanismo por delito ·
#               16 desenlaces alternativos · 17 estadística espacial ·
#               18 dosis refechada con años de quiebre · 19 recesión 2008-09 ·
#               20 formas del índice y corresidentes · 21 transiciones,
#               trabajo del padre y cotejo con el CEEY · 22 bosque causal ·
#               23 figuras · 99 resumen y validaciones
#
# Cada script corre en un entorno nuevo. Si uno falla, los demás siguen y el
# error queda en output/logs/tiempos_y_estado.csv. La primera corrida lee 1.9
# GB de microdatos de defunciones (unos minutos); las siguientes reutilizan el
# panel guardado. Tiempo total aproximado: 15 a 30 minutos sin el bosque causal;
# el bosque con su prueba de permutación agrega del orden de una hora
# (EJECUTAR_BOSQUE y N_PERM_BOSQUE en 00_configuracion.R).
# =============================================================================
source("scripts/00_configuracion.R", encoding = "UTF-8")
Sys.setenv(REPLICA_RAIZ = RAIZ)

PASOS <- c(
  "scripts/limpieza/01_poblacion.R",
  "scripts/limpieza/02_panel_sesnsp_estatal.R",
  "scripts/limpieza/03_emovi_muestra.R",
  "scripts/limpieza/04_defunciones_inegi.R",
  "scripts/limpieza/05_insumos_municipales.R",
  "scripts/resultados/10_disenio_estatal.R",
  "scripts/resultados/11_municipal_sesnsp.R",
  if (EJECUTAR_CONGLOMERADOS) "scripts/resultados/12_conglomerados.R",
  "scripts/resultados/13_inegi_estatal.R",
  "scripts/resultados/14_municipal_inegi.R",
  "scripts/resultados/15_terciles_y_delitos.R",
  "scripts/resultados/16_desenlaces_alternativos.R",
  if (EJECUTAR_ESPACIAL) "scripts/resultados/17_espacial.R",
  if (EJECUTAR_CONGLOMERADOS) "scripts/resultados/18_refechado_quiebres.R",   # usa los conglomerados del 12
  "scripts/resultados/19_recesion_2008.R",
  "scripts/resultados/20_indices_alternativos.R",
  "scripts/resultados/21_transiciones_y_cotejo_ceey.R",
  if (EJECUTAR_BOSQUE) "scripts/resultados/22_bosque_causal.R",
  "scripts/resultados/23_figuras.R",
  "scripts/resultados/99_resumen_y_validaciones.R"
)

estado <- data.frame(script = PASOS, estado = NA_character_, segundos = NA_real_, error = NA_character_)
for (i in seq_along(PASOS)) {
  cat("\n\n########## ", PASOS[i], " ##########\n")
  t0 <- Sys.time()
  r <- tryCatch({
    sys.source(file.path(RAIZ, PASOS[i]), envir = new.env(parent = globalenv()), keep.source = FALSE,
               toplevel.env = globalenv())
    "ok"
  }, error = function(e) { message("ERROR en ", PASOS[i], ": ", conditionMessage(e)); paste("error:", conditionMessage(e)) })
  estado$estado[i] <- if (identical(r, "ok")) "ok" else "error"
  estado$error[i] <- if (identical(r, "ok")) "" else r
  estado$segundos[i] <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  write.csv(estado, file.path(RUTAS$logs, "tiempos_y_estado.csv"), row.names = FALSE)
}
writeLines(capture.output(sessionInfo()), file.path(RUTAS$logs, "sessionInfo.txt"))
print(estado[, c("script", "estado", "segundos")], row.names = FALSE)
cat("\nResultados: output/resultados.json · Comprobaciones: output/tablas/comprobaciones.csv\n")
