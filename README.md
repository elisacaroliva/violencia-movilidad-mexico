# Violencia del crimen organizado y movilidad intergeneracional en México

Código en R del artículo *Crecer durante la guerra contra el narcotráfico: violencia del crimen organizado y movilidad social intergeneracional en México*. Equipo 4: Flores Peralta, Revilla de la Torre, Ortega Jiménez y Oliva Vázquez (Tecnológico de Monterrey).

El paquete parte de las bases públicas originales y produce todas las cifras, cuadros y estadísticos del artículo. Ningún número del texto se escribe a mano: todos salen de `output/resultados.json` (la versión publicada está en `resultados_publicados/resultados.json`).

## Pregunta y diseño

¿La exposición a la violencia del crimen organizado entre los 10 y los 18 años cambió cuánto depende la posición socioeconómica adulta de la del hogar de origen?

- **Persistencia.** Se mide con la pendiente rango-rango (Chetty et al., 2014). Ordena a cada persona por los activos de su hogar a los 14 años y por los de su hogar actual, dentro de su generación.
- **Por qué una triple diferencia.** Las comparaciones simples fallan:
  - entre lugares, porque el norte ya era más violento y más móvil antes del repunte;
  - entre cohortes, porque la persistencia venía subiendo entre generaciones no expuestas.

  La triple diferencia exige que el efecto aparezca entre lugares y entre cohortes a la vez.
- **Diseño principal.** Compara 821 municipios dentro de su entidad según el aumento de su tasa de homicidio (actas de defunción del INEGI) entre 1990-2006 y 2007-2017.
- **Diseño estatal.** Usa un índice de cuatro delitos del SESNSP. Sirve como contraste y como punto de partida.

## Qué se puede replicar y con qué datos

| Datos disponibles | Qué corre |
|---|---|
| Sólo lo que trae el repositorio | Población (CONAPO), índices de violencia del SESNSP, homicidios del INEGI (a partir de los paneles agregados de `data/insumos/defunciones`), conglomerados de trayectorias, años de quiebre, choque de la recesión, estadística espacial de la violencia y las figuras 1, 5, B1 y B3 (archivos `figura_1`, `figura_5`, `figura_G1` y `figura_G3`). Los scripts que necesitan la encuesta quedan como "omitido" en `output/logs/tiempos_y_estado.csv`. |
| Más la ESRU-EMOVI 2023 del CEEY | Todo el artículo: los dos diseños, las pruebas de robustez, la estadística espacial de la movilidad, el bosque causal y todas las figuras. La llave municipal del CEEY agrega el análisis de migración entre municipios. |

`resultados_publicados/` contiene la salida de la corrida completa: `resultados.json` con todas las cifras, un CSV por cuadro, las figuras y los logs con las comprobaciones. Sirve para consultar los resultados sin correr nada y para cotejar una réplica.

Al terminar, `99_resumen_y_validaciones.R` compara cada cifra calculada con la publicada y reporta cuántas coinciden por módulo. Las que difieren quedan en `output/tablas/cotejo_diferencias.csv`. Con la misma semilla deben coincidir también las cantidades que dependen de sorteos, salvo diferencias de versión de R o de los paquetes.

## Cómo correrlo

1. Si tienes acceso a la ESRU-EMOVI 2023, colócala según `INSTRUCCIONES_DATOS.md`. Sin ella, el paquete corre la parte pública.
2. Abre el archivo `.Rproj` de la carpeta en RStudio.
3. Instala los paquetes, una sola vez:
   ```r
   install.packages(c("haven", "jsonlite", "data.table", "readxl", "cluster", "dbscan", "sf", "spdep", "grf"))
   ```
4. Corre `source("scripts/00_correr_todo.R")`.
5. Revisa:
   - `output/logs/tiempos_y_estado.csv`: cada script debe decir `ok` (u `omitido` si falta la encuesta).
   - `output/tablas/comprobaciones.csv`: las comprobaciones de cada script.
     - "pasa" o "revisar": propiedades que deben cumplirse por construcción.
     - "informativo": diagnósticos estadísticos, como el equilibrio, la variación identificadora o el número de conglomerados.
   - `output/logs/log_99_resumen_y_validaciones.txt`: el cotejo con los resultados publicados.
   - `output/resultados.json`, `output/tablas/` y `output/figuras/`: cifras, cuadros y figuras de esta corrida.

Tiempo de corrida con todas las bases: unos 30 minutos, más alrededor de una hora del bosque causal. Sólo con las bases públicas: unos 15 minutos.

## Estructura

```
data/raw/      bases originales, sin modificar (las del CEEY y las defunciones se agregan a mano)
data/insumos/  paneles de homicidios del INEGI ya agregados, para correr sin los 1.9 GB de microdatos
data/clean/    bases intermedias que produce el propio código (no se publican)
resultados_publicados/  salida de la corrida completa, para consulta y cotejo
scripts/
  00_configuracion.R   rutas, parámetros e interruptores
  00_correr_todo.R     corre todo en orden
  funciones/           estimador, errores agrupados, rangos, índices, permutación, lectura de DBF
  limpieza/            01-05: de las bases crudas a las variables del modelo
  resultados/          10-22: estimaciones; 23: figuras; 99: resumen y validaciones
output/        resultados.json, tablas, figuras y logs de cada corrida
```

## Del artículo al código

La numeración sigue la versión corregida del artículo; los anexos A (detalle metodológico) y B (mapas) corresponden a los anexos F y G del borrador. Los archivos de los mapas del anexo B conservan el nombre `figura_G1` a `figura_G6`.

| Artículo | Script |
|---|---|
| Figura 1 (delitos registrados) | `02_panel_sesnsp_estatal.R`; se dibuja en `23_figuras.R` |
| Sección 3.1 (índices de activos y muestra) | `03_emovi_muestra.R` |
| Cuadro 1 y figura 2 (descriptivos y dosis estatal) | `10_disenio_estatal.R`; `23_figuras.R` |
| Sección 4.1 (comparaciones simples) | `10_disenio_estatal.R` |
| **Cuadro 2 y figura 3b (diseño municipal, seis medidas)** | `14_municipal_inegi.R`; renglón 6 en `17_espacial.R` |
| Cuadro 3, paneles A y B (inferencia, violencia previa, composición y migración) | `14_municipal_inegi.R` y `20_indices_alternativos.R` |
| Cuadro 3, panel C (vecinos) | `17_espacial.R` |
| Figura 4 (efecto por percentil de origen) | `10_disenio_estatal.R` y `14_municipal_inegi.R`; se dibuja en `23_figuras.R` |
| Cuadro 4 (heterogeneidad por delito y por origen; bosque causal) | `15_terciles_y_delitos.R`, `21_transiciones_y_cotejo_ceey.R` y `22_bosque_causal.R` |
| Cuadro 5 (otras variables de resultado) | `16_desenlaces_alternativos.R` |
| Cuadro 6 y figura 3a (diseño estatal) | `10_disenio_estatal.R` |
| Figura 5 y cuadro A1 (conglomerados) | `12_conglomerados.R`; `23_figuras.R` |
| Cuadro 7, figura 6 y figuras B1 a B6 (estadística espacial) | `17_espacial.R`; `23_figuras.R` |
| Cuadro A2 (dosis refechada) | `18_refechado_quiebres.R` |
| Cuadro A3 (siete formas del índice) | `20_indices_alternativos.R` |
| Cuadro A4 (tres definiciones del tratamiento estatal) | `13_inegi_estatal.R` |
| Cuadro A5 (heterogeneidad y primera etapa estatal) | `10_disenio_estatal.R` |
| Cuadro A6 (cada delito por separado) | `15_terciles_y_delitos.R` |
| Cuadro A7 (conteos contra tasas) | `11_municipal_sesnsp.R` |
| Cuadro A8 (cotejo con el CEEY) | `21_transiciones_y_cotejo_ceey.R` |
| Anexo A.9 (recesión de 2008-2009) | `19_recesion_2008.R` |

## Decisiones de método que conviene conocer

- **Inferencia.** Mínimos cuadrados ponderados con el factor de expansión.
  - Los errores se agrupan por entidad en el diseño estatal y por municipio en el municipal, con la corrección CR1.
  - Con 31 entidades, el diseño estatal se complementa con una prueba de aleatorización de 2 000 reasignaciones.
  - Las pruebas conjuntas usan F con G − 1 grados de libertad.
- **Rangos.** Son percentiles ponderados dentro de la cohorte de nacimiento.
  - Los empates se ordenan por fila, para que el resultado sea reproducible.
  - En la escolaridad hay miles de empates, así que el rango de escolaridad es sensible a esta regla.
- **Denominadores.** Toda la población viene de CONAPO, a mitad de año. La municipal usa la reconstrucción 1990-2040.
- **Homicidios.** Se leen directamente de las actas de defunción del INEGI.
  - Se agrupan por año de ocurrencia.
  - Se toman las defunciones que el propio INEGI clasifica como presunto homicidio.
- **Tasas municipales.**
  - En las regresiones se usan tasas del periodo completo: defunciones sumadas entre población sumada.
  - En la estadística espacial se suavizan con Bayes empírico.
- **Comprobaciones.** Cada script verifica lo que debe cumplirse sin importar el resultado: rangos uniformes dentro de cada cohorte, estandarizaciones, panel balanceado, coeficientes estimables, equivalencia entre la regresión y la permutación, matriz de vecindad bien construida, centro de la distribución de permutación de Moran, correcciones de Holm. También reporta diagnósticos sin umbral, como el equilibrio de la dosis frente a características previas a la exposición o la varianza de la dosis que queda tras los efectos fijos.
- **Semilla 20261102.** Se fija en todo lo aleatorio: permutaciones, k-medias, submuestras y LISA.

## Paquetes de R

Obligatorios: `haven`, `jsonlite`, `data.table`, `readxl`. Por módulo: `cluster` y `dbscan` (12), `sf` y `spdep` (17 y mapas del 23), `grf` (22). Los interruptores de `00_configuracion.R` permiten omitir los módulos que los requieren.

## Licencia y datos

El código se distribuye con licencia MIT (`LICENSE`): puede usarse, modificarse y redistribuirse libremente citando a los autores.

Las bases incluidas conservan los términos de sus fuentes (SESNSP, CONAPO, INEGI, PhantomInsights). La ESRU-EMOVI y la llave municipal son del CEEY y se piden directamente a esa institución.

## Uso de inteligencia artificial

El código se escribió con asistencia de un modelo de lenguaje. Cada resultado se verifica con las validaciones de `99_resumen_y_validaciones.R` y se revisa contra los datos fuente.
