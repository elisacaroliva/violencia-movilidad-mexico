# Violencia del crimen organizado y movilidad intergeneracional en México

Código en R que reproduce el análisis del artículo *Crecer durante la guerra contra el narcotráfico: violencia del crimen organizado y movilidad social intergeneracional en México*, de Flores Peralta, Revilla de la Torre, Ortega Jiménez y Oliva Vázquez (Tecnológico de Monterrey).

El código parte de las bases originales y produce todas las cifras, cuadros y figuras del artículo. Ninguna cifra se escribe a mano: todas se guardan en `output/resultados.json`. La salida de una corrida completa viene incluida en `resultados_publicados/`, para consultarla sin correr nada o para compararla con una réplica.

## Pregunta de investigación

Entre 2007 y 2017 la violencia del crimen organizado en México aumentó de manera abrupta y desigual entre regiones. La pregunta es si crecer expuesto a esa violencia, entre los 10 y los 18 años, cambió **cuánto depende la posición socioeconómica de una persona adulta de la de su hogar de origen**. Es decir, se estudia el efecto de la violencia sobre la persistencia intergeneracional, no sobre el nivel medio de bienestar.

El signo del efecto no es evidente de antemano. La violencia puede dañar más a quienes vienen de hogares pobres, que tienen menos medios para protegerse o mudarse, y entonces aumenta la persistencia. También puede dañar más a hogares de ingreso medio y alto (por ejemplo, con la extorsión a negocios), y entonces la reduce. Por eso el código estima el efecto sobre la persistencia y, por separado, sobre distintos puntos de la distribución de origen y para distintos delitos.

## Medición

### Posición de origen y de destino

La fuente es la **ESRU-EMOVI 2023** del Centro de Estudios Espinosa Yglesias (CEEY), una encuesta nacional de movilidad social a personas de 25 a 64 años. La encuesta pregunta por el hogar en que la persona vivía a los 14 años y por su hogar actual.

- **Índices de recursos del hogar.** La encuesta no pregunta el ingreso del hogar de origen, y recordar un ingreso de hace décadas sería poco confiable. Los bienes y servicios del hogar (refrigerador, automóvil, piso firme, número de cuartos) se recuerdan mejor. El origen y el destino se miden con el primer componente principal de 42 y 39 reactivos de este tipo, respectivamente, más el número de cuartos.
- **Rangos percentiles.** Cada índice se convierte en un rango percentil ponderado por el factor de expansión, dentro de la cohorte de nacimiento. Así se compara a cada persona con su propia generación.
- **Persistencia.** Se mide con la **pendiente rango-rango** (Chetty et al., 2014): la pendiente de la regresión del rango de destino sobre el de origen. Una pendiente de 1 indica que el lugar en la distribución se hereda por completo; una de 0, que no depende del origen.

### Exposición a la violencia

La exposición de cada persona combina **dónde** creció y **cuándo**:

- **Dónde.** El lugar es la entidad o el municipio donde vivía a los 14 años, según la propia encuesta. Se usa el lugar de la adolescencia y no el actual porque mudarse puede ser una consecuencia de la violencia.
- **Cuándo.** La fracción de la ventana formativa (de los 10 a los 18 años) que cayó en 2007 o después. Vale 0 para quienes nacieron antes de 1989 y 1 para quienes nacieron desde 1997.
- **Dosis.** Es el producto de la intensidad de violencia del lugar por esa fracción.

La intensidad se mide de dos formas, una para cada diseño:

- **Diseño estatal.** Índice de cuatro delitos asociados al crimen organizado (homicidio doloso, extorsión, secuestro y robo en carreteras con violencia), con datos del **SESNSP**, 1997-2017. Cada tasa por 100 000 habitantes se estandariza y el índice es su promedio simple; la intensidad de la entidad es el promedio del índice en 2007-2017.
- **Diseño municipal (principal).** Tasa de homicidio construida con las **actas de defunción del INEGI**, por municipio de ocurrencia, 1990-2017. La medida principal es el **aumento** de la tasa, log(1 + tasa 2007-2017) − log(1 + tasa 1990-2006), comparado contra los demás municipios de la misma entidad. Las actas de defunción, a diferencia de las denuncias, no dependen de que alguien denuncie, cuentan víctimas y no expedientes, y empiezan en 1990. Esto último permite distinguir al municipio que se volvió violento del que ya lo era.

Los denominadores de todas las tasas son la población a mitad de año de **CONAPO**.

## Estrategia empírica

### Por qué no bastan las comparaciones simples

- **Entre lugares.** Comparar la persistencia de entidades violentas y no violentas confunde la violencia con diferencias anteriores: el norte del país ya era más violento y más móvil antes de 2007.
- **Entre cohortes.** Comparar generaciones expuestas y no expuestas confunde la violencia con la tendencia generacional: la persistencia ya venía cambiando entre generaciones que crecieron antes del repunte.

### Triple diferencia

El modelo exige que el efecto aparezca a la vez entre lugares, entre cohortes y a lo largo de la distribución de origen:

```
r_des = b1 r_ori + b2 D + b3 (r_ori × D)
        + a(lugar) + g(cohorte) + a(lugar) × r_ori + g(cohorte) × r_ori + error
```

- `r_ori` y `r_des` son los rangos de origen y destino; `D` es la dosis.
- La pendiente de una persona es `b1 + b3 D`, así que **`b3` mide el cambio en la persistencia por unidad de dosis**.
- Los efectos fijos de lugar por rango, `a(lugar) × r_ori`, absorben las diferencias permanentes de persistencia entre lugares. Los de cohorte por rango, `g(cohorte) × r_ori`, absorben la tendencia generacional.
- El efecto sobre el rango esperado de quien nace en el percentil p es `b2 + p b3`. Se reporta para p = 10, 25, 50, 75 y 90.
- Los coeficientes se expresan por una desviación estándar de la medida de violencia.

El supuesto de identificación es que, sin el repunte, la persistencia de los lugares que se volvieron más violentos habría evolucionado entre generaciones igual que la de los demás lugares de la misma entidad. El código lo pone a prueba con un estudio de eventos: las generaciones cuya ventana formativa cerró antes de 2007 no pudieron ser afectadas, así que sus coeficientes deben ser cero.

### Estimación e inferencia

- Mínimos cuadrados ponderados con el factor de expansión de la encuesta.
- Errores estándar agrupados por entidad en el diseño estatal y por municipio de origen en el municipal, con la corrección de muestra finita CR1. Las pruebas conjuntas usan una F con G − 1 grados de libertad en el denominador, donde G es el número de conglomerados.
- Con solo 31 entidades, el diseño estatal se complementa con una **prueba de aleatorización**: la intensidad se reasigna al azar entre entidades 2 000 veces y se compara el `b3` observado con su distribución bajo esas reasignaciones.
- Cuando se prueban varias hipótesis a la vez (delitos por separado, desenlaces alternativos), los valores p se corrigen por el método de Holm.

### Pruebas de validez y extensiones

| Pregunta | Prueba | Script |
|---|---|---|
| ¿Había tendencias previas? | Estudio de eventos por grupo de año de nacimiento | 10, 14 |
| ¿La violencia anterior al repunte ya predecía el resultado? | Placebo con la violencia de 1990-2006 asignada a quienes crecieron en 1990-2006 | 14 |
| ¿Los municipios con mayor aumento eran distintos antes? | Equilibrio de características previas; efectos fijos de municipio y de municipio por rango; pendiente de las cohortes no expuestas contra el aumento futuro | 14, 24 |
| ¿Los errores subestiman la incertidumbre por correlación espacial? | Errores de Conley (50, 100 y 200 km) y agrupados por entidad | 24 |
| ¿Importa cómo se construye la exposición? | Exposición año por año; ventana de 14 a 18 años; violencia de 10 a 13 años contra el rango de origen | 24 |
| ¿La violencia de los municipios vecinos contamina la comparación? | Diseño con la violencia propia y la de los vecinos | 17 |
| ¿Importa a quién se incluye? | Sin quienes viven con sus padres; con migrantes entre entidades; quienes se mudaron de municipio frente a quienes se quedaron | 10, 14, 20, 24 |
| ¿Confunde la recesión de 2008-2009? | Caída del PIB estatal como control | 19 |
| ¿El repunte empezó en 2007 en todas partes? | Años de quiebre estimados por grupo de entidades y por entidad | 12, 18 |
| ¿Hay efectos opuestos que se cancelan? | Efectos por tercil de origen, por delito y por trabajo del padre; bosque causal | 15, 21, 22 |
| ¿Depende del desenlace? | Ocho desenlaces alternativos (ingreso, escolaridad, empleo, afiliación al IMSS, ocupación no manual) y transiciones entre quintiles | 16, 21 |

## Muestras

- **Muestra estatal.** 15 558 personas nacidas entre 1959 y 1998, en 31 entidades, que viven hoy en la entidad donde vivían a los 14 años. La dosis se asigna por el lugar de la adolescencia; la especificación que incluye a quienes migraron de entidad se estima como robustez.
- **Muestra municipal.** 15 529 personas de esa muestra con municipio de residencia a los 14 años válido y tasa de homicidio del INEGI, en 821 municipios.

## Qué se puede replicar con cada conjunto de datos

Los microdatos de la ESRU-EMOVI 2023 los distribuye el CEEY a solicitud y no pueden publicarse en este repositorio. El código detecta si están disponibles y, si no, corre solo la parte que usa fuentes públicas.

| Datos disponibles | Qué corre |
|---|---|
| Solo lo que trae el repositorio | Población (CONAPO), índices de violencia del SESNSP, homicidios del INEGI (a partir de paneles ya agregados), conglomerados de trayectorias estatales, años de quiebre, choque de la recesión, estadística espacial de la violencia y las figuras que no usan la encuesta. Los scripts que necesitan la encuesta quedan como "omitido" en `output/logs/tiempos_y_estado.csv`. |
| Más la ESRU-EMOVI 2023 | Todo el análisis: ambos diseños, todas las pruebas de validez, la estadística espacial de la movilidad, el bosque causal y todas las figuras. La llave de municipio de residencia actual, también del CEEY, agrega el análisis de migración entre municipios. |

`INSTRUCCIONES_DATOS.md` describe cada fuente y cómo obtener las que no vienen incluidas.

## Cómo correrlo

1. Si tienes acceso a la ESRU-EMOVI 2023, coloca los archivos según `INSTRUCCIONES_DATOS.md`.
2. Abre el archivo `.Rproj` de la carpeta en RStudio.
3. Instala los paquetes una sola vez:
   ```r
   install.packages(c("haven", "jsonlite", "data.table", "readxl", "cluster", "dbscan", "sf", "spdep", "grf"))
   ```
4. Ejecuta `source("scripts/00_correr_todo.R")`.

Tiempo aproximado: unos 30 minutos con todas las bases, más cerca de una hora del bosque causal con su prueba de permutación; unos 15 minutos solo con las bases públicas. Los interruptores de `scripts/00_configuracion.R` permiten omitir los módulos más lentos o los que requieren paquetes adicionales.

### Qué revisar después de correrlo

- `output/logs/tiempos_y_estado.csv`: cada script debe terminar en `ok` (u `omitido` si falta la encuesta).
- `output/tablas/comprobaciones.csv`: las verificaciones internas de cada script (ver abajo).
- `output/logs/log_99_resumen_y_validaciones.txt`: cuántas cifras coinciden con las de `resultados_publicados/`. Las que difieren se listan en `output/tablas/cotejo_diferencias.csv`.
- `output/resultados.json`, `output/tablas/` y `output/figuras/`: cifras, cuadros y figuras.

## Verificaciones internas

Cada script comprueba propiedades que deben cumplirse por construcción, sin importar cuál sea el resultado sustantivo. Ejemplos: que los rangos tengan media 0.5 dentro de cada cohorte, que las medidas estandarizadas tengan media 0 y desviación 1, que el panel esté completo, que los coeficientes de interés no sean colineales con los efectos fijos, que la permutación reproduzca exactamente la estimación por regresión, que la matriz de vecindad espacial esté bien construida. Estas comprobaciones se marcan como "pasa" o "revisar".

Además, cada script reporta diagnósticos sin umbral para que el lector los juzgue ("informativo"): el equilibrio de la dosis frente a características previas a la exposición, la variación de la dosis que queda después de los efectos fijos y el número de conglomerados.

`99_resumen_y_validaciones.R` comprueba también que los módulos que estiman lo mismo por caminos distintos lleguen al mismo número; si no coinciden, hay un error de programación, no un hallazgo.

### Reproducibilidad de los procedimientos aleatorios

Todo lo aleatorio (permutaciones, k-medias, submuestras, LISA, bosque causal) usa la semilla 20261102. Con todas las bases, una réplica debe coincidir con `resultados_publicados/`, salvo diferencias menores por la versión de R o de los paquetes. Sin la encuesta hay dos diferencias esperadas: el número de municipios con movilidad estimada sale en cero, y los estadísticos z de Moran por delito cambian ligeramente, porque `17_espacial.R` fija la semilla una sola vez y, al saltarse la parte de la movilidad, los sorteos posteriores son otros. Los I de Moran no dependen de esos sorteos.

## Estructura del repositorio

```
data/raw/               bases originales, sin modificar
data/insumos/           paneles de homicidios del INEGI ya agregados (evitan descargar 1.9 GB de microdatos)
data/clean/             bases intermedias que produce el código (no se publican)
scripts/
  00_configuracion.R    rutas, parámetros e interruptores
  00_correr_todo.R      corre todos los scripts en orden
  funciones/            estimador con errores agrupados, rangos, índices, permutación, lectura de archivos DBF
  limpieza/             01-05: de las bases originales a las variables del modelo
  resultados/           10-24: estimaciones y figuras; 99: resumen y validaciones
output/                 resultados de cada corrida: resultados.json, tablas, figuras y logs
resultados_publicados/  salida de la corrida completa
```

Cada script empieza con un encabezado que explica su propósito, sus insumos, sus salidas y su correspondencia con el artículo. Las secciones internas están marcadas con el formato de RStudio (`# Título ----`) y aparecen en el índice del editor.

### Scripts

| Script | Qué hace |
|---|---|
| `01_poblacion.R` | Población a mitad de año por entidad y municipio (CONAPO), denominador de todas las tasas |
| `02_panel_sesnsp_estatal.R` | Panel entidad-año de los cuatro delitos e índice estatal de violencia |
| `03_emovi_muestra.R` | Índices de recursos, rangos, dosis estatal y muestra analítica |
| `04_defunciones_inegi.R` | Homicidios por municipio y año a partir de las actas de defunción |
| `05_insumos_municipales.R` | Muestra municipal, tasas de homicidio por periodo y mapa municipal |
| `10_disenio_estatal.R` | Diseño estatal: descriptivos, triple diferencia, potencia, permutación, estudio de eventos, heterogeneidad |
| `11_municipal_sesnsp.R` | Diseño municipal con denuncias del SESNSP: conteos contra tasas |
| `12_conglomerados.R` | Agrupamiento de las trayectorias estatales de violencia |
| `13_inegi_estatal.R` | Diseño estatal con tres definiciones del tratamiento |
| `14_municipal_inegi.R` | Diseño principal: municipios dentro de su entidad, homicidios del INEGI |
| `15_terciles_y_delitos.R` | Mecanismo: efectos por tercil de origen y por delito |
| `16_desenlaces_alternativos.R` | Ocho desenlaces distintos del rango de activos |
| `17_espacial.R` | Moran, LISA, movilidad por municipio y violencia de los vecinos |
| `18_refechado_quiebres.R` | Dosis con el año de inicio de la violencia estimado para cada región |
| `19_recesion_2008.R` | Control por la recesión de 2008-2009 |
| `20_indices_alternativos.R` | Otras formas de agregar los delitos; con y sin corresidentes |
| `21_transiciones_y_cotejo_ceey.R` | Trabajo del padre, transiciones entre quintiles y cotejo con cifras publicadas por el CEEY |
| `22_bosque_causal.R` | Heterogeneidad del efecto con un bosque causal |
| `23_figuras.R` | Figuras |
| `24_revision_comentarios.R` | Pruebas adicionales de identificación del diseño municipal |
| `99_resumen_y_validaciones.R` | Reúne resultados, verifica consistencia y compara con la salida publicada |

## Del artículo al código

La numeración corresponde a la versión del artículo enviada a *Desarrollo y Sociedad*. Las rutas de la última columna son relativas a `output/` (y a `resultados_publicados/` para la corrida completa). Los nombres de los archivos de figura no coinciden con el número de figura del artículo; la tabla indica cuál corresponde a cuál.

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

**Material complementario.** El código también produce análisis que no aparecen en el artículo y que sirven como consulta: la figura de los componentes de la dosis estatal (`figura_2_exposicion.png`), la de los conglomerados (`figura_5_conglomerados.png`), el LISA bivariado de movilidad y violencia (`figura_6_lisa_bivariado.png`), seis mapas complementarios (`figura_G1` a `figura_G6`), la comparación de conteos contra tasas del SESNSP (`11_municipal_sesnsp.R`) y siete formas alternativas del índice estatal (`20_indices_alternativos.R`).

## Decisiones de medición que conviene conocer

- **Rangos y empates.** Los empates (hogares con los mismos activos, personas con los mismos años de escolaridad) se ordenan según el orden de las filas de la encuesta, para que el resultado sea reproducible. En la escolaridad hay muchos empates, así que el rango de escolaridad es sensible a esta regla.
- **Homicidios.** Se usan las defunciones que el propio INEGI clasifica como presunto homicidio, una clasificación consistente a través del cambio de la CIE-9 a la CIE-10 en 1998. Se agrupan por año de **ocurrencia**, no de registro.
- **Tasas municipales.** En las regresiones, la tasa de un periodo es la suma de defunciones entre la suma de población del periodo; así un año aislado no domina en municipios chicos. En la estadística espacial, las tasas se suavizan además con Bayes empírico, que acerca la tasa de un municipio pequeño a la media nacional en proporción a su ruido.
- **Ventana formativa.** Se fija en los 10 a 18 años; el código estima también variantes de 14 a 17 y de 14 a 18 años.
- **Alcance de la medición.** El destino se mide entre los 25 y los 64 años, de modo que las generaciones más expuestas se observan en la adultez temprana, y parte de ellas aún vive con sus padres. El origen es retrospectivo, reportado por la propia persona, incluido el municipio en que vivía a los 14 años.

## Paquetes de R

Indispensables: `haven`, `jsonlite`, `data.table`, `readxl`. Por módulo: `cluster` y `dbscan` (script 12), `sf` y `spdep` (script 17 y mapas del 23), `grf` (script 22).

## Licencia y datos

El código se distribuye con licencia MIT (`LICENSE`): puede usarse, modificarse y redistribuirse citando a los autores.

Las bases incluidas conservan los términos de sus fuentes (SESNSP, CONAPO, INEGI y el repositorio público PhantomInsights/mexico-geojson para los polígonos municipales). La ESRU-EMOVI 2023 y la llave de municipio de residencia son del CEEY y se solicitan directamente a esa institución.

## Uso de inteligencia artificial

El código se escribió con asistencia de un modelo de lenguaje. Cada resultado se verifica con las comprobaciones descritas arriba y se coteja con los datos fuente.
