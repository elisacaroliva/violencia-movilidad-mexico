# Violencia del crimen organizado y movilidad intergeneracional en México

Código en R del artículo *Crecer durante la guerra contra el narcotráfico: violencia del crimen organizado y movilidad social intergeneracional en México*. Equipo 4: Flores Peralta, Revilla de la Torre, Ortega Jiménez y Oliva Vázquez (Tecnológico de Monterrey).

El paquete parte de las bases públicas originales y produce todas las cifras, cuadros y estadísticos del artículo. Ningún número del texto se escribe a mano: todos salen de `output/resultados.json`.

## Pregunta y diseño

¿La exposición a la violencia del crimen organizado entre los 10 y los 18 años cambió cuánto depende la posición socioeconómica adulta de la del hogar de origen?

- **Persistencia.** Se mide con la pendiente rango-rango (Chetty et al., 2014). Ordena a cada persona por los activos de su hogar a los 14 años y por los de su hogar actual, dentro de su generación.
- **Por qué una triple diferencia.** Las comparaciones simples fallan:
  - entre lugares, porque el norte ya era más violento y más móvil antes del repunte;
  - entre cohortes, porque la persistencia venía subiendo entre generaciones no expuestas.

  La triple diferencia exige que el efecto aparezca entre lugares y entre cohortes a la vez.
- **Diseño principal.** Compara 821 municipios dentro de su entidad según el aumento de su tasa de homicidio (actas de defunción del INEGI) entre 1990-2006 y 2007-2017.
- **Diseño estatal.** Usa un índice de cuatro delitos del SESNSP. Sirve como contraste y como punto de partida.

## Cómo correrlo

1. Consigue las bases que no vienen en el repositorio, según `INSTRUCCIONES_DATOS.md`:
   - la ESRU-EMOVI 2023 y la llave municipal, que distribuye el CEEY a solicitud;
   - las defunciones del INEGI, 1.9 GB.

   Las demás bases públicas ya están en `data/raw/`.
2. Abre el archivo `.Rproj` de la carpeta en RStudio.
3. Instala los paquetes, una sola vez:
   ```r
   install.packages(c("haven", "jsonlite", "data.table", "readxl", "cluster", "dbscan", "sf", "spdep", "grf"))
   ```
4. Corre `source("scripts/00_correr_todo.R")`.
5. Revisa:
   - `output/logs/tiempos_y_estado.csv`: todos los scripts deben decir `ok`.
   - `output/tablas/comprobaciones.csv`: comprobaciones de cada script. "pasa" o "revisar" para propiedades que deben cumplirse por construcción; "informativo" para diagnósticos estadísticos (equilibrio, variación identificadora, número de conglomerados).
   - `output/resultados.json`: todas las cifras.
   - `output/tablas/`: un CSV por cuadro.
   - `output/figuras/`: las figuras del artículo.

El repositorio ya incluye la salida de la última corrida completa (`output/`), para consultarla sin correr nada. Tiempo de corrida: unos 30 minutos, más alrededor de una hora del bosque causal.

## Estructura

```
data/raw/      bases originales, sin modificar (las del CEEY y las defunciones se agregan a mano)
data/clean/    bases intermedias que produce el propio código (no se publican)
scripts/
  00_configuracion.R   rutas, parámetros e interruptores
  00_correr_todo.R     corre todo en orden
  funciones/           estimador, errores agrupados, rangos, índices, permutación, lectura de DBF
  limpieza/            01-05: de las bases crudas a las variables del modelo
  resultados/          10-22: estimaciones; 23: figuras; 99: resumen y validaciones
output/        resultados.json, tablas, figuras, logs
```

## Del artículo al código

| Artículo | Script |
|---|---|
| Fig. 1 (delitos registrados) | `02_panel_sesnsp_estatal.R` → `serie_nacional_delitos.csv` |
| §3: índices de activos, muestra | `03_emovi_muestra.R` |
| Cuadro 1 (descriptivos) | `10_disenio_estatal.R` |
| §4.1 (comparaciones simples) | `10_disenio_estatal.R`, sección J |
| Cuadro 2 y fig. 3a (diseño estatal) | `10_disenio_estatal.R` |
| Cuadro 3 y fig. 4 (conglomerados) | `12_conglomerados.R` |
| Cuadro 4 (tres definiciones del tratamiento) | `13_inegi_estatal.R` |
| **Cuadro 5 y fig. 3b (diseño principal)** | `14_municipal_inegi.R` |
| Cuadro 6 (placebo, sin corresidentes, migración) | `14_municipal_inegi.R` |
| Cuadro 6 (vecinos) | `17_espacial.R` |
| Cuadro 6 (delitos por separado) | `15_terciles_y_delitos.R` |
| Cuadro 7 (efecto por percentil de origen) | `10_disenio_estatal.R` (K) y `14_municipal_inegi.R` (G) |
| Cuadro 8 (mecanismo por delito) | `15_terciles_y_delitos.R` |
| Cuadro 9 (otros desenlaces) | `16_desenlaces_alternativos.R` |
| Cuadro 10 y fig. 5 (estadística espacial) | `17_espacial.R` |
| Cuadros F3 y F4 | `10_disenio_estatal.R` (I) y `11_municipal_sesnsp.R` |
| Cuadro F1 (dosis refechada con años de quiebre) | `18_refechado_quiebres.R` |
| Recesión de 2008-2009 (PIB estatal) | `19_recesion_2008.R` |
| Cuadro F2 (siete formas del índice; corresidentes) | `20_indices_alternativos.R` |
| Cuadro F5 (cotejo con el CEEY), transiciones, trabajo del padre | `21_transiciones_y_cotejo_ceey.R` |
| Figuras 1 a 5 y G1 a G6 | `23_figuras.R` (en `output/figuras`) |
| Cuadro 8, panel C (bosque causal) | `22_bosque_causal.R` |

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

## Uso de inteligencia artificial

El código se escribió con asistencia de un modelo de lenguaje. Cada resultado se verifica con las validaciones de `99_resumen_y_validaciones.R` y se revisa contra los datos fuente.
