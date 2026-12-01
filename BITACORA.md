# Bitácora del código

Registro de decisiones, validaciones y resultados del paquete en R. Las entradas más recientes van arriba.

---

## Entrada 9 — 1 de diciembre de 2026 — Comentarios del código

- Se reescribieron los comentarios de los 24 scripts para que un lector que no conoce el proyecto entienda qué hace cada parte: encabezado con propósito, insumos, salidas y correspondencia con los cuadros y figuras de la versión final del artículo; secciones marcadas con el formato de RStudio (`# Título ----`), que aparecen en el índice del editor.
- Se quitaron los comentarios sobre el historial de revisiones y se corrigieron dos descripciones que no coincidían con el código (las figuras que se dibujan sin la encuesta en `23_figuras.R` y la referencia de numeración de cuadros en `10_disenio_estatal.R`).
- El código no cambió: con el analizador de R se comprobó que los 24 archivos producen exactamente la misma secuencia de instrucciones que antes. Los resultados de `resultados_publicados/` siguen vigentes.
- El README se reescribió para un lector externo: pregunta, medición, estrategia empírica (modelo, supuesto de identificación, inferencia), pruebas de validez, muestras, qué se replica con cada conjunto de datos, verificaciones internas y correspondencia entre el artículo y el código.

---

## Entrada 8 — 1 de diciembre de 2026 — Cierre de la base metodológica

- **No se crea más código, validación ni propuesta metodológica.** La base metodológica que existe (scripts 01 a 24 y 99, y la salida en `resultados_publicados/`) es la que queda para el artículo.
- **Lo que sigue es robustecer el texto del artículo.** Las correcciones solo cambian la perspectiva, reestructuran oraciones o se fundamentan en la literatura que el artículo ya cita, y se apoyan en las cifras ya calculadas. El texto no afirma nada que no pueda contrastarse con ellas.
- **Características aceptadas de la medición.** El destino se mide en la adultez temprana y parte de los expuestos vive con sus padres; el origen es retrospectivo, a los 14 años, incluido el municipio de esa edad. Son el alcance del resultado, no errores.

---

## Entrada 7 — 30 de noviembre de 2026 — Script 24 en el paquete, cuadros de la versión final y validación pública

### Por qué

La segunda ronda de comentarios del artículo (28 de noviembre) agregó pruebas al diseño municipal que se calcularon con `24_revision_comentarios.R`. El script existía y se había corrido en la carpeta local, pero no estaba en `00_correr_todo.R`, no guardaba sus comprobaciones, no estaba en el README ni en esta bitácora, y no se había subido a GitHub. Las cifras del cuadro 3, del cuadro A2 y de las secciones 4.3 y 4.5 del artículo no se podían replicar desde el repositorio.

Esta entrada corrige lo dicho en la entrada 5: los efectos fijos de municipio por rango (comentario 19) sí se estimaron, en el bloque A2 del script 24, porque la segunda ronda de comentarios los pidió y el artículo final los reporta.

### Qué hace el script 24

Pone a prueba la identificación del diseño principal (aumento de homicidios del INEGI, municipios comparados dentro de su entidad). Parte de la misma especificación que el script 14 y comprueba que la reproduce.

| Bloque | Prueba | Dónde está en el artículo |
|---|---|---|
| A1 | Agrega la medida municipal sola y su interacción con el rango | Cuadro 3, renglón 4 |
| A2 | Efectos fijos de municipio y de municipio por rango | Cuadro 3, renglón 5 |
| A3 | Pendiente de las cohortes no expuestas contra el aumento futuro | Sección 4.3 |
| B1 | Errores de Conley con cortes de 50, 100 y 200 km | Cuadro 3, renglón 3 y nota |
| B2 | Errores agrupados por entidad | Cuadro 3, renglón 2 |
| C1 | Exposición anual de cada cohorte en su municipio | Cuadro 3, renglón 7 |
| C2 | Ventana de los 14 a los 18 años | Cuadro 3, renglón 8 |
| C3 | La exposición entre los 10 y los 13 años contra el rango de origen | Sección 4.5 |
| D1 | Incluye a quienes migraron a otra entidad | Cuadro 3, renglón 11 |
| D2 | Heterogeneidad por sexo | Cuadro 3, renglón 13 y sección 5.2 |
| E | Equilibrio de características municipales previas al repunte | Cuadro A2 y sección 4.2 |

### Cambios al código

1. **`00_correr_todo.R`.** Corre el 24 después del 23 y antes del 99. En la versión de GitHub, el 24 está en la lista de scripts que necesitan la ESRU-EMOVI 2023, así que sin la encuesta queda como "omitido".
2. **`24_revision_comentarios.R`.**
   - Guarda sus comprobaciones y su log con `escribir_log()`, como los demás scripts. Antes el log se escribía, pero las comprobaciones no llegaban a `output/tablas/comprobaciones.csv`.
   - La comprobación de la especificación base ya no compara contra un número escrito a mano (−0.0322). Si existe la salida del script 14, compara contra ella con tolerancia de 1e-8.
   - Guarda su resultado bajo la clave `revision_comentarios`, para que entre a `output/resultados.json` como un solo bloque y no como doce claves sueltas.
   - Escribe dos tablas: `cuadro3_revision_comentarios.csv` (sus renglones del cuadro 3) y `cuadroA2_equilibrio_municipal.csv`.
3. **`99_resumen_y_validaciones.R`.** Dos comprobaciones nuevas de consistencia entre módulos: el 24 parte del mismo coeficiente y la misma muestra que el 14, y sus errores agrupados por entidad son los mismos que los del 14.
4. **`README.md`.** La tabla "Del artículo al código" sigue la numeración de la versión final del artículo (cuadros 1 a 7, figuras 1 a 3, cuadros A1 a A3) e incluye el archivo de salida de cada cuadro y figura. Los archivos de figura conservan sus nombres: la figura 2 del artículo es `figura_3_evento.png` y la figura 3 es `figura_4_perfil_percentil.png`. Las salidas que salieron del artículo por extensión se listan aparte como material de consulta.

### Comprobación

- El script 24 se corrió en Linux (R 4.3.3) con las bases intermedias de la carpeta local. El log salió idéntico al de la corrida en Windows del 29 de noviembre, línea por línea, salvo el texto de la comprobación que se reescribió.
- Después se corrió el 99. `output/resultados.json` quedó igual que antes, con una sola clave nueva (`revision_comentarios`).
- Comprobaciones del paquete: 76 pasan, 0 por revisar y 28 diagnósticos informativos.

### Cifras del script 24 (por d.e. de la medida principal)

- **Base:** β₃ = −0.0322 (0.0207).
- **A1:** −0.0157 (0.0237). **A2:** −0.0181 (0.0251). **A3:** −0.0152 (0.0100), p = 0.13.
- **Conley:** ee de 0.0195, 0.0182 y 0.0187 con 50, 100 y 200 km. **Por entidad:** 0.0247.
- **C1:** −0.0360 (0.0238); su correlación con la dosis principal es 0.764. **C2:** −0.0230 (0.0179). **C3:** +0.00 (1.06) puntos, p = 0.999.
- **D1:** −0.0344 (0.0205), con 17 730 personas; 14.4 % migró de entidad. **D2:** diferencia mujeres menos hombres +0.0247 (0.0404), p = 0.54.
- **E:** ninguna característica previa se asocia con el aumento municipal (todas con p de 0.43 o más).

### Validación de la versión pública (sólo GitHub)

Elisa corrió el 30 de noviembre una copia del repositorio sin la encuesta.

- **Estado.** Todos los scripts públicos terminaron en `ok` y los que necesitan la encuesta quedaron en "omitido".
- **Comprobaciones.** 30 pasan, 0 por revisar.
- **Cotejo con `resultados_publicados/`.** Coinciden 505 de 512 cifras comparables. Las siete diferencias son esperadas:
  - `espacial.municipios_movilidad` sale en 0 en lugar de 543, porque la movilidad municipal necesita la encuesta;
  - seis estadísticos z de Moran por delito difieren en la primera o segunda decimal. `17_espacial.R` fija la semilla una vez al inicio, y sin la encuesta se salta la parte de la movilidad, así que los sorteos posteriores son otros. Los I de Moran no dependen de los sorteos.
- **La copia era anterior al último commit.** Tenía las versiones previas de `README.md`, `BITACORA.md` y los scripts 14, 20 y 23 (por eso produjo `figura_4_conglomerados.png` con la numeración vieja). Los scripts 14 y 20 se omiten sin la encuesta, así que el resultado de la validación no cambia, pero conviene repetirla con la versión actual del repositorio.

---

## Entrada 6 — 26 de noviembre de 2026 — Numeración final del artículo y versión pública

### Numeración del artículo

La versión corregida del artículo renumeró sus cuadros y figuras, y los anexos F y G del borrador pasaron a ser los anexos A (detalle metodológico) y B (mapas). El `README.md` liga ahora cada cuadro y figura con el script que lo produce con la numeración nueva, igual que el cuadro C1 del anexo C del artículo. Los nombres de los archivos no cambian: los mapas del anexo B siguen como `figura_G1` a `figura_G6`, para no romper rutas.

### Comprobación del script 23

- **Problema.** La comprobación "se escribieron todas las figuras" esperaba 11 archivos. Con la figura 4 nueva son 12, así que la corrida completa del 26 de noviembre marcó `[REVISAR]` aunque las 12 figuras existen.
- **Corrección.** La condición espera 12 archivos con la estadística espacial y 5 sin ella. En la versión pública, que puede correr sin la encuesta, espera 5 + 7 con la ESRU-EMOVI y 2 + 2 sin ella.
- **Resultado.** `23_figuras.R` se volvió a correr el 26 de noviembre: las dos comprobaciones pasan y el log publicado ya es el de esa corrida.

### Versión pública

Se llevaron al repositorio público los cambios de la entrada 5 (scripts 14, 20 y 23) y la salida de la corrida completa: las 12 figuras, los logs y comprobaciones de los scripts 14, 20, 23 y 99, `resultados.json` y los resultados de `municipal_inegi` e `indices_alternativos`. Las figuras con la numeración anterior (`figura_4_conglomerados`, `figura_5_lisa_bivariado`) se retiraron.

---

## Entrada 5 — 26 de noviembre de 2026 — Pendientes de la revisión del artículo

Se agregaron al código las tres piezas que el artículo necesitaba y que no estaban calculadas. Solo se construyó lo que el texto ya anunciaba como resultado; lo que nunca se mencionó en el texto (efectos fijos de municipio por rango, que pidió el comentario 19) se dejó fuera, y el artículo explica por qué no se usan. Los scripts 14 y 20 se corrieron en Linux con R 4.3.3: todas las cifras que ya existían salieron idénticas a las de la corrida en Windows (R 4.5.2), lo que confirma que el paquete se reproduce entre plataformas.

### 1. Prueba formal de la diferencia entre quienes se quedaron y quienes se mudaron (script 14, sección F2)

- **Por qué.** El texto decía que "el resultado es el mismo entre quienes se quedaron y quienes salieron". Las dos estimaciones salen de muestras separadas, cada una con su propia estandarización, así que no se podían comparar.
- **Qué hace.** Un solo modelo con todas las variables interactuadas con la indicadora de mudanza (equivale a las dos regresiones por separado), expresado por d.e. de la muestra completa y con errores agrupados por municipio de origen, para que la covarianza entre los dos grupos de un mismo municipio entre en el error de la diferencia.
- **Resultado (aumento, medida principal).** Quedaron: p25 −0.49 (0.96). Se mudaron: p25 +0.15 (1.67). Diferencia en β₃ +0.044 (0.045), p = 0.33; en p25 +0.64 (1.95), p = 0.74; prueba conjunta F = 1.76, p = 0.17.
- **Resultado (nivel).** Diferencia en β₃ +0.015 (0.037), p = 0.69; en p25 −0.74 (1.61), p = 0.65; conjunta F = 0.11, p = 0.90.
- **Lectura.** No hay evidencia de que el efecto difiera, pero la prueba tiene poca potencia: el intervalo de la diferencia en p25 abarca casi ±4 puntos. El artículo debe decir "no encontramos diferencia", no "el resultado es el mismo".

### 2. Figura del perfil por percentil (script 23, figura 4)

- Sustituye al cuadro del perfil por percentil, como sugirió el comentario 34. Lee lo que ya guardan los scripts 10 (sección K) y 14 (sección G); no estima nada nuevo.
- Las figuras siguientes se renumeran: conglomerados pasa a `figura_5_conglomerados.png` y el LISA bivariado a `figura_6_lisa_bivariado.png`. Los archivos ya generados se renombraron; no hace falta volver a correr los mapas.

### 3. Primer componente principal de los cuatro delitos (script 20)

- **Problema.** El diagnóstico del script 02 daba 34 % de varianza y el script 20 daba 35 % con peso casi nulo para el robo en carreteras.
- **Causa.** El script 20 usaba todos los años, 1997-2017. Antes de 2002 el robo en carreteras no tiene registro y entra como cero, lo que le quitaba peso de manera artificial.
- **Corrección.** El script 20 calcula el componente con 2002-2017, como el 02. Ahora coinciden: 34 % de la varianza; pesos homicidio 0.38, extorsión 0.35, secuestro 0.34 y robo en carreteras −0.08.
- **Efecto en los resultados.** El diseño estatal con esos pesos pasa de β₃ +0.0245 (0.0222) a +0.0275 (0.0218) y de p25 −0.67 (0.92) a −0.63 (0.98). La conclusión no cambia: ninguna forma del índice se distingue de cero.

### Archivos que cambiaron

- Scripts: `14_municipal_inegi.R`, `20_indices_alternativos.R`, `23_figuras.R`, `README.md`.
- Salidas: `municipal_inegi`, `indices_alternativos`, `resultados.json`, `tf2_indices_alternativos.csv`, `comprobaciones.csv` (70 pasan, ninguna por revisar), los logs 14, 20 y 99, y la figura 4 nueva.

### Pendiente

- Correr `23_figuras.R` completo en RStudio para regenerar su log con la figura nueva.
- Llevar estos tres cambios a la versión de GitHub (hecho en la entrada 6).

---

## Entrada 4 — 25 de noviembre de 2026 — Bosque causal y repositorio público

### Bosque causal (script 22)

Corrió completo, con 200 permutaciones. Comprobaciones: 68 pasan, ninguna por revisar.

- **Efecto promedio** sobre residuos, en puntos de rango por d.e.: aumento −0.90 (0.64); nivel +0.45 (0.58). Son idénticos a los de la corrida anterior, porque no dependen del bosque.
- **Heterogeneidad: no hay evidencia.**
  - Aumento: calibración +0.35 (0.74); Q5 − Q1 = +1.06 (2.19); p de permutación 0.35.
  - Nivel: calibración −1.08 (0.72); Q5 − Q1 = +0.21 (1.82); p de permutación 0.77.
- **Diferencia con la corrida anterior.** La implementación anterior del bosque (otra biblioteca) encontraba heterogeneidad significativa en la medida de nivel: calibración +1.24, Q5 − Q1 = +5.4 y p de permutación 0.005. Con `grf` desaparece. Las dos implementaciones difieren en cómo eligen las divisiones (balance mínimo de las hojas, estabilización de las divisiones), y el resultado no sobrevive al cambio. **Para el artículo:** la heterogeneidad del bosque causal no debe presentarse como hallazgo; a lo más, como un resultado frágil.

### Repositorio público

- Se publicó en GitHub como `violencia-movilidad-mexico`.
- **No se publican:**
  - las bases del CEEY (ESRU-EMOVI 2023 y llave municipal), que se distribuyen a solicitud;
  - las defunciones del INEGI, por tamaño;
  - `data/clean/`, que contiene microdatos derivados de la encuesta;
  - el archivo municipal del análisis espacial (`espacial_municipios`), porque trae estimaciones de municipios con muy pocos encuestados.
- `INSTRUCCIONES_DATOS.md` explica cómo conseguir cada base que falta.
- **Licencia:** MIT para el código. Las bases conservan los términos de sus fuentes.

### Réplica sin las bases restringidas

- **Defunciones.** El script 04 escribe los seis paneles de homicidios (entidad y municipio; ocurrencia, residencia y hombres de 15 a 39) en `data/insumos/defunciones/`. Son agregados de una fuente pública, así que se publican; sin los DBF, el 04 parte de ellos y todo lo demás corre igual.
- **ESRU-EMOVI.**
  - `00_configuracion.R` detecta si están los microdatos (`HAY_EMOVI`).
  - Sin ellos, `00_correr_todo.R` marca como "omitido" los scripts que sólo usan la encuesta.
  - Los que mezclan fuentes corren su parte pública: 05, 12, 13, 17, 18, 19 y 23.
  - Con las bases del repositorio se reproducen la población, los índices de violencia, los homicidios del INEGI, los conglomerados, los años de quiebre, el choque de la recesión, la estadística espacial de la violencia y las figuras 1, 4, G1 y G3.
- **Resultados de referencia.** La salida de la corrida completa se publica en `resultados_publicados/`. El script 99 compara cada cifra calculada con la publicada y deja las diferencias en `output/tablas/cotejo_diferencias.csv`.

---

## Entrada 3 — 25 de noviembre de 2026 — Primeras corridas, módulos 18-22 y figuras

### Primera corrida (scripts 01-17 y 99)

53 comprobaciones pasan, ninguna por revisar.

- **El script 11 no terminaba.** Su cuadro junta renglones con columnas distintas y `rbind` se detenía. Se corrigió la función que arma los cuadros (`filas_a_df`).
- **Cifras principales:**
  - Diseño estatal: b3 = +0.016 (ee 0.025; p de permutación 0.62). Tendencias previas: F = 0.42, p = 0.79. EMD = 10.9% de la pendiente base (0.650).
  - Diseño municipal, aumento del INEGI (principal): b3 = −0.032 (0.021); efecto en p25 = +0.01 (0.87), IC [−1.70, +1.71], que contiene el −1.57 de Sharkey y Torrats-Espinosa.
  - Placebo con violencia 1990-2006: p25 = +0.15 (0.42).

### Segunda corrida (con los módulos 18-21)

Todos los scripts terminan salvo el 22 (bosque causal), que necesita el paquete `grf`.

- **Refechado (18).** Quiebres por conglomerado: 2008, 2011 y 2009. b3: calendario común +0.016 (0.025); por conglomerado +0.033 (0.035); por entidad +0.010 (0.048). Tendencias previas con el calendario por conglomerado: p = 0.83.
- **Recesión (19).** La contracción 2007-2009 casi no se correlaciona con la intensidad de violencia (−0.09). b3 no se mueve: +0.016 en las cuatro especificaciones.
- **Formas del índice (20).** b3 entre −0.022 (sólo robo en carreteras) y +0.044 (sólo extorsión); ninguno significativo. Sin corresidentes, el aumento municipal pasa de −0.032 a +0.001.
- **Transiciones y CEEY (21).**
  - Permanencia en Q1: −0.028 (0.038) por d.e.; su EMD equivale a 34% de la pendiente base, contra 11% de la triple diferencia.
  - Cotejo con el CEEY: nacional 49.3 contra 50; norte 17.5 contra 37; sur 61.3 contra 64.

### Cotejo con la corrida anterior

Las cifras deterministas coinciden salvo:

- las que usan el rango de escolaridad. El código anterior ordenaba los empates con un algoritmo de ordenamiento no estable, y con miles de empates el orden no puede reproducirse exactamente; aquí los empates se ordenan por fila;
- el orden de las entidades con el mismo año de quiebre en el cuadro de quiebres (los valores son iguales);
- cuentas de los cuadrantes LISA, que dependen de las permutaciones.

### Módulos nuevos, traducidos del código original

- `18_refechado_quiebres.R`: refechado de la dosis por quiebre estructural.
- `19_recesion_2008.R`: control por la contracción de 2008-2009.
- `20_indices_alternativos.R`: siete formas del índice; diseño municipal sin corresidentes.
- `21_transiciones_y_cotejo_ceey.R`: trabajo del padre (diseño estatal), transiciones por quintil y cotejo con el CEEY.
- `22_bosque_causal.R`: bosque causal con permutación (`grf`).
- `23_figuras.R`: figuras 1 a 5 y G1 a G6.
- **Ampliaciones de módulos existentes, tomadas del mismo código:**
  - 11: perfil por percentil del diseño municipal.
  - 12: métricas contra el modelo de una sola trayectoria y DBSCAN municipal.
  - 17: z de Moran, cambio de movilidad entre generaciones, perfil regional, riqueza por municipio, LISA de extorsión y secuestro.
  - 10: referencia de Sharkey y Torrats-Espinosa.
- La ESRU-EMOVI 2017 no se usa: el código original sólo trae la armonización de las dos rondas, sin un análisis que la use.

- Revisar las figuras.

---

## Entrada 2 — 25 de noviembre de 2026 — Población municipal, PIB y comprobaciones

### Datos

- **Población municipal de CONAPO (2024).** Se incorporó la base nacional en Excel.
  - Trae `POB_MIT_MUN` y `POB_MIT_ENT` para 2 475 municipios, de 1990 a 2040.
  - La suma de los municipios reproduce exactamente la población de cada entidad.
  - Desde ahora, la población estatal del índice de violencia también es `POB_MIT_ENT`. Así, el diseño estatal y el municipal comparten denominador.
  - La conciliación estatal 1950-2070 queda como respaldo fuera de 1990-2040.
- **PIB por entidad federativa (INEGI, base 2018, 2003-2024).** Se descargó de los datos abiertos del INEGI para el módulo de la recesión.
- **ESRU-EMOVI 2017.** Se incorporaron las bases de entrevistado (17,665 registros) y hogar, con su diccionario, para el cotejo entre rondas.
- **Nombre de la carpeta.** El proyecto se llama ahora `Código_Final_NCTFO` y su archivo de RStudio es `Código_Final_NCTFO.Rproj`.

### Comprobaciones

Cada script registra dos tipos de comprobaciones en `output/logs/comprobaciones/`, y el script 99 las junta en `output/tablas/comprobaciones.csv`.

**Propiedades que deben cumplirse por construcción** ("pasa" o "revisar"):
- paneles completos y sin duplicados;
- estandarizaciones con media 0 y desviación estándar 1;
- rangos uniformes dentro de cada cohorte;
- dosis nula antes de 1989;
- coeficientes de interés estimables;
- residuo ponderado con media cero;
- la permutación reproduce el b3 de la regresión;
- tasas suavizadas entre la tasa cruda y la media nacional;
- matriz de vecindad estandarizada y sin islas;
- distribución de permutación de Moran centrada en −1/(n−1);
- correcciones de Holm no menores que el valor p original;
- consistencia entre módulos que estiman lo mismo por caminos distintos.

**Diagnósticos estadísticos sin umbral** ("informativo"):
- equilibrio de la dosis frente a características previas a la exposición (escolaridad de los padres, origen rural, sexo);
- proporción de la varianza de la dosis que no absorben los efectos fijos;
- número y tamaño de los conglomerados;
- correlación entre los cuatro delitos y peso del primer componente;
- homicidios sin municipio identificable;
- silueta máxima de los conglomerados.

### Pendiente

- Primera corrida completa y registro de resultados.
- Módulos por agregar (ver `README.md`).

---

## Entrada 1 — 25 de noviembre de 2026 — Construcción del paquete

### Qué se hizo

- Estructura del proyecto: limpieza (01-05), resultados (10-17), resumen y validaciones (99). Todos los parámetros están en `00_configuracion.R`.
- Todo insumo intermedio se construye desde las bases originales:
  - población de CONAPO;
  - SESNSP estatal y municipal;
  - ESRU-EMOVI 2023 y la llave de municipio de residencia;
  - microdatos de defunciones del INEGI 1990-2020;
  - mapa municipal 2020.
- Las defunciones se leen directamente de los DBF, campo por campo.

### Decisiones de método

1. **Denominadores.** Se usa CONAPO a mitad de año: la conciliación demográfica para las entidades y la reconstrucción municipal 1990-2040 para los municipios. Interpolar entre censos obligaría a extrapolar hacia los noventa con el crecimiento de la década siguiente.
2. **Homicidio.** Se cuentan las defunciones con presunto homicidio según el INEGI, por año de ocurrencia.
   - El año viene con dos dígitos hasta 1997 y con cuatro desde 1998.
   - Los códigos 99 y 9999 son "no especificado".
3. **Índice estatal.** Promedio simple de las tasas estandarizadas de cuatro delitos. El peso igual evita estimar ponderaciones con 32 entidades.
4. **Rangos.** Los empates se ordenan por fila. Esto vuelve reproducible el rango de escolaridad, que tiene miles de empates.
5. **Inferencia.**
   - Errores agrupados CR1.
   - Pruebas conjuntas con F(q, G − 1).
   - En el diseño estatal, prueba de aleatorización.
   - Holm cuando se prueban varias medidas o desenlaces.
6. **Conglomerados.** Se numeran del más grande al más pequeño.

### Validaciones de los datos

- **Defunciones 1990-2020.** Están los 31 años. Los totales nacionales por año de ocurrencia coinciden con los que publica el INEGI: 11 502 homicidios en 1990 y 8 866 en 2007.
- **Panel estatal del SESNSP.** 32 entidades por 21 años.

### Pendiente

- **Primera corrida completa.** Los resultados se registrarán en la entrada 2.
- **Módulos por agregar.** Ver `README.md`.
