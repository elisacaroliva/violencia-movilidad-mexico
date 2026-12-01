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
| Sólo lo que trae el repositorio | Población (CONAPO), índices de violencia del SESNSP, homicidios del INEGI (a partir de los paneles agregados de `data/insumos/defunciones`), conglomerados de trayectorias, años de quiebre, choque de la recesión, estadística espacial de la violencia, la figura 1 del artículo y tres figuras de consulta (archivos `figura_1_delitos`, `figura_5_conglomerados`, `figura_G1` y `figura_G3`). Los scripts que necesitan la encuesta quedan como "omitido" en `output/logs/tiempos_y_estado.csv`. |
| Más la ESRU-EMOVI 2023 del CEEY | Todo el artículo: los dos diseños, las pruebas de robustez (incluidas las del script 24), la estadística espacial de la movilidad, el bosque causal y todas las figuras. La llave municipal del CEEY agrega el análisis de migración entre municipios. |

`resultados_publicados/` contiene la salida de la corrida completa: `resultados.json` con todas las cifras, un CSV por cuadro, las figuras y los logs con las comprobaciones. Sirve para consultar los resultados sin correr nada y para cotejar una réplica.

Al terminar, `99_resumen_y_validaciones.R` compara cada cifra calculada con la publicada y reporta cuántas coinciden por módulo. Las que difieren quedan en `output/tablas/cotejo_diferencias.csv`. Con todas las bases y la misma semilla deben coincidir también las cantidades que dependen de sorteos, salvo diferencias de versión de R o de los paquetes. Sin la encuesta hay dos diferencias esperadas: el número de municipios con movilidad estimada sale en cero, y los estadísticos z de Moran por delito cambian ligeramente, porque `17_espacial.R` fija la semilla una sola vez y, al saltarse la parte de la movilidad, los sorteos posteriores son otros. Los I de Moran y sus valores p no cambian de forma sustantiva.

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
  resultados/          10-22: estimaciones; 23: figuras; 24: pruebas adicionales del diseño
                       municipal (revisión de comentarios); 99: resumen y validaciones
output/        resultados.json, tablas, figuras y logs de cada corrida
```

## Del artículo al código

La numeración sigue la versión final del artículo (manuscrito para *Desarrollo y Sociedad*): cuadros 1 a 7, figuras 1 a 3 y anexos A (detalle metodológico), B (código y datos) y C (uso de inteligencia artificial). Algunos archivos de figuras conservan el nombre de una numeración anterior para no romper rutas; la última columna dice cuál es cuál. Las rutas de la última columna son relativas a `output/`; la salida de la corrida completa está en las mismas rutas dentro de `resultados_publicados/`.

| Artículo | Script | Archivo de salida |
|---|---|---|
| Figura 1 (delitos registrados, 1997-2017) | `02_panel_sesnsp_estatal.R`; se dibuja en `23_figuras.R` | `figuras/figura_1_delitos.png` |
| Sección 3.1 (índices de activos y muestra) | `03_emovi_muestra.R` | `logs/log_03_emovi_muestra.txt` |
| Sección 3.2 (homicidios del INEGI y correlación con el SESNSP) | `04_defunciones_inegi.R` y `13_inegi_estatal.R` | `resultados.json` (`inegi`) |
| Cuadro 1 (estadísticas descriptivas) | `10_disenio_estatal.R` | `tablas/t1_descriptivas.csv` |
| Sección 4.1 (comparaciones simples) | `10_disenio_estatal.R` | `resultados.json` (`corr_entidades`, `pendiente_por_cohorte`) |
| Sección 4.2 (equilibrio de la dosis estatal y municipal) | `10_disenio_estatal.R` y `14_municipal_inegi.R`; el equilibrio municipal previo, en `24_revision_comentarios.R` | `resultados.json` |
| Sección 4.3 (pendiente previa de las cohortes no expuestas) | `24_revision_comentarios.R` (bloque A3) | `resultados.json` (`revision_comentarios`) |
| Sección 4.5 (la exposición de 10 a 13 años y el rango de origen; recesión) | `24_revision_comentarios.R` (bloque C3) y `19_recesion_2008.R` | `resultados.json` |
| **Cuadro 2 (diseño municipal, seis medidas)** | `14_municipal_inegi.R`; renglón 6 en `17_espacial.R` | `tablas/tm_municipal_inegi.csv` |
| Figura 2 (estudio de eventos; panel a estatal, panel b municipal) | `10_disenio_estatal.R` y `14_municipal_inegi.R`; se dibuja en `23_figuras.R` | `figuras/figura_3_evento.png` |
| Cuadro 3, renglones 1, 6 y 12 (principal, placebo y diferencia entre quienes se mudaron y quienes se quedaron) | `14_municipal_inegi.R` | `tablas/tm_municipal_inegi.csv` |
| Cuadro 3, renglones 2 a 5, 7, 8, 11 y 13 (errores por entidad y de Conley, diferencias permanentes, exposición anual, ventana de 14 a 18, migrantes, sexo) | `24_revision_comentarios.R` | `tablas/cuadro3_revision_comentarios.csv` |
| Cuadro 3, renglón 9 (violencia de los municipios vecinos) | `17_espacial.R` | `resultados.json` (`espacial`) |
| Cuadro 3, renglón 10 (sin corresidentes) | `20_indices_alternativos.R` | `resultados.json` (`indices_alternativos`) |
| Figura 3 (efecto por percentil de origen) | `10_disenio_estatal.R` y `14_municipal_inegi.R`; se dibuja en `23_figuras.R` | `figuras/figura_4_perfil_percentil.png` |
| Cuadro 4 (heterogeneidad por delito y por origen; bosque causal) | `15_terciles_y_delitos.R` y `21_transiciones_y_cotejo_ceey.R` (paneles A y B); `22_bosque_causal.R` (panel C) | `tablas/t5_heterogeneidad.csv` y `resultados.json` |
| Cuadro 5 (otros desenlaces) | `16_desenlaces_alternativos.R` | `tablas/ty_desenlaces_alternativos.csv` |
| Cuadro 6 (diseño estatal) | `10_disenio_estatal.R` | `tablas/t2_principal.csv` y `tablas/t3_capas.csv` |
| Sección 5.6 (calendario del repunte y violencia previa estatal) | `12_conglomerados.R`, `18_refechado_quiebres.R` y `13_inegi_estatal.R` | `tablas/tf1_dosis_refechada.csv` y `tablas/t9_tres_definiciones.csv` |
| Cuadro 7 (estadística espacial) | `17_espacial.R` | `resultados.json` (`espacial`, `espacial2`) |
| Sección 5.8 (qué descartan los intervalos) | `10_disenio_estatal.R`, `14_municipal_inegi.R`, `20_indices_alternativos.R` y `24_revision_comentarios.R` | `resultados.json` |
| Cuadro A1 (conglomerados) | `12_conglomerados.R` | `tablas/t9_silueta.csv` y `tablas/t8_por_conglomerado.csv` |
| Anexo A.2 (defunciones y recesión) | `04_defunciones_inegi.R`, `13_inegi_estatal.R` y `19_recesion_2008.R` | `tablas/homicidios_nacionales_inegi.csv` y `tablas/tf_recesion.csv` |
| Anexo A.3 y cuadro A2 (pruebas adicionales y equilibrio municipal previo) | `14_municipal_inegi.R` y `24_revision_comentarios.R` | `tablas/cuadroA2_equilibrio_municipal.csv` |
| Anexo A.4 (métodos espaciales y bosque causal) | `17_espacial.R` y `22_bosque_causal.R` | `resultados.json` |
| Cuadro A3 (cotejo con el CEEY) | `21_transiciones_y_cotejo_ceey.R` | `tablas/tf5_cotejo_ceey.csv` |

**Salidas que el paquete conserva aunque ya no están en el artículo.** La figura de la dosis estatal (`figura_2_exposicion.png`), la de los conglomerados (`figura_5_conglomerados.png`), el LISA bivariado (`figura_6_lisa_bivariado.png`), los seis mapas complementarios (`figura_G1` a `figura_G6`), los conteos contra tasas del SESNSP (`11_municipal_sesnsp.R`) y las siete formas del índice estatal (`20_indices_alternativos.R`). Salieron del manuscrito para cumplir el límite de extensión de la revista; se conservan como material de consulta.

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
