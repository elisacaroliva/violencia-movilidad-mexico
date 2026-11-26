# Bitácora del código

Registro de decisiones, validaciones y resultados del paquete en R. Las entradas más recientes van arriba.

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
