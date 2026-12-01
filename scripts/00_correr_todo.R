# 00_correr_todo.R — corre el proyecto completo, de los datos crudos al
#                    archivo de resultados
#
# Uso
#   Abrir el archivo .Rproj de la carpeta en RStudio y ejecutar
#     source("scripts/00_correr_todo.R")
#   Cada script también puede correrse por separado, siempre que antes hayan
#   corrido los scripts de los que depende (el orden de la lista PASOS).
#
# Estructura del proyecto
#   limpieza/    Convierte las fuentes originales en bases intermedias
#                (data/clean). No estima nada.
#                01 población (CONAPO) · 02 índice estatal de violencia
#                (SESNSP) · 03 encuesta, rangos y dosis (ESRU-EMOVI 2023) ·
#                04 homicidios en las actas de defunción (INEGI) ·
#                05 muestra y medidas municipales
#   resultados/  Estima los modelos y escribe tablas, figuras y resultados
#                (output/).
#                10 diseño estatal · 11 municipal con el SESNSP (conteos y
#                tasas) · 12 conglomerados de trayectorias · 13 tres
#                definiciones del tratamiento estatal · 14 diseño principal
#                (municipal, homicidios del INEGI) · 15 mecanismo por delito ·
#                16 desenlaces alternativos · 17 estadística espacial ·
#                18 dosis refechada con años de quiebre · 19 recesión 2008-09 ·
#                20 formas del índice y corresidentes · 21 transiciones,
#                trabajo del padre y cotejo con el CEEY · 22 bosque causal ·
#                23 figuras · 24 pruebas de identificación del diseño
#                municipal · 99 resumen y validaciones
#   funciones/   Funciones comunes (regresión, rangos, permutación, lectura
#                de archivos); las carga 00_configuracion.R.
#
# Datos restringidos
#   Los microdatos de la ESRU-EMOVI 2023 los distribuye el CEEY a solicitud y
#   no pueden publicarse. Sin ellos se corre la parte que sólo usa fuentes
#   públicas y lo demás se marca como "omitido" (ver HAY_EMOVI en
#   00_configuracion.R e INSTRUCCIONES_DATOS.md).
#
# Ejecución y tiempos
#   Cada script corre en un entorno nuevo, de modo que ninguno depende de
#   objetos que otro haya dejado en memoria: todo lo que se comparte pasa por
#   archivos. Si un script falla, los demás siguen y el error queda en
#   output/logs/tiempos_y_estado.csv. Si están los microdatos de defunciones
#   (1.9 GB), la primera corrida los lee en unos minutos; si no, se usan los
#   paneles de homicidios ya agregados de data/insumos/defunciones. Tiempo
#   total aproximado: de 15 a 30 minutos sin el bosque causal; el bosque, con
#   su prueba de permutación, agrega del orden de una hora (EJECUTAR_BOSQUE y
#   N_PERM_BOSQUE en 00_configuracion.R).

source("scripts/00_configuracion.R", encoding = "UTF-8")
Sys.setenv(REPLICA_RAIZ = RAIZ)

# Scripts que no pueden correr sin los microdatos de la ESRU-EMOVI 2023. Los
# que mezclan fuentes (por ejemplo 12, 17 o 23) no están en la lista: revisan
# HAY_EMOVI por dentro y corren su parte pública.
REQUIEREN_EMOVI <- c("03_emovi_muestra", "10_disenio_estatal", "11_municipal_sesnsp", "14_municipal_inegi",
                     "15_terciles_y_delitos", "16_desenlaces_alternativos", "20_indices_alternativos",
                     "21_transiciones_y_cotejo_ceey", "22_bosque_causal", "24_revision_comentarios")

# Orden de ejecución. Los scripts condicionados a un interruptor de
# 00_configuracion.R se quitan de la lista cuando el interruptor está en FALSE.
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
  "scripts/resultados/24_revision_comentarios.R",   # cuadro 3 (parte) y cuadro A2
  "scripts/resultados/99_resumen_y_validaciones.R"
)

# Bucle de ejecución ----
# Para cada script se registra si terminó ("ok"), si falló ("error", con el
# mensaje) o si se omitió por falta de la encuesta, y cuántos segundos tardó.
# La tabla de estado se reescribe después de cada script, así que queda al día
# aunque la corrida se interrumpa.
estado <- data.frame(script = PASOS, estado = NA_character_, segundos = NA_real_, error = NA_character_)
for (i in seq_along(PASOS)) {
  cat("\n\n########## ", PASOS[i], " ##########\n")
  t0 <- Sys.time()
  if (!HAY_EMOVI && sub("\\.R$", "", basename(PASOS[i])) %in% REQUIEREN_EMOVI) {
    estado$estado[i] <- "omitido"; estado$error[i] <- "requiere la ESRU-EMOVI 2023 (ver INSTRUCCIONES_DATOS.md)"
    estado$segundos[i] <- 0; write.csv(estado, file.path(RUTAS$logs, "tiempos_y_estado.csv"), row.names = FALSE)
    next
  }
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
# Versión de R y de los paquetes usados, para documentar el entorno de la
# corrida.
writeLines(capture.output(sessionInfo()), file.path(RUTAS$logs, "sessionInfo.txt"))
print(estado[, c("script", "estado", "segundos")], row.names = FALSE)
cat("\nResultados: output/resultados.json · Comprobaciones: output/tablas/comprobaciones.csv\n")
