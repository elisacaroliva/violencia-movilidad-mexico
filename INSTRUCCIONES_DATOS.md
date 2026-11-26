# Datos del proyecto

Todas las bases van en `data/raw/` y no se modifican. Todo lo intermedio lo produce el código en `data/clean/`.

## Bases incluidas en el repositorio

Son públicas y ya están en su carpeta.

| Carpeta | Archivo | Fuente | Uso |
|---|---|---|---|
| `sesnsp/` | `IDEFC_MAnterior.csv` | SESNSP, incidencia delictiva estatal del fuero común, metodología anterior, 1997-2017 (gob.mx/sesnsp, datos abiertos) | Índice estatal de cuatro delitos |
| `sesnsp_municipal/` | `IDM_MAnterior_ago2024.csv` | SESNSP, incidencia delictiva municipal, metodología anterior, 2011-2017 | Diseño municipal SESNSP e índice municipal de cuatro delitos |
| `conapo/` | `00_Pob_Mitad_1950_2070.csv` | CONAPO, conciliación demográfica 1950-2019 y proyecciones 2020-2070, población a mitad de año por entidad | Población estatal fuera de 1990-2040 (respaldo) |
| `conapo_municipal/00_Republica_mexicana/` | `3_Indicadores_Dem_00_RM.xlsx` y su descriptor | CONAPO (2024), *Reconstrucción y proyecciones de la población de los municipios de México 1990-2040*, base nacional | Población a mitad de año por municipio y por entidad, 1990-2040 |
| `geo/` | `mexico.zip` | Polígonos municipales del Marco Geoestadístico 2020 del INEGI en GeoJSON (repositorio público PhantomInsights/mexico-geojson, carpeta 2020) | Mapa de 2 469 municipios |
| `pib/` | `conjunto_de_datos_pibe_actividad_pibe2024_r.csv` | INEGI, PIB por entidad federativa, base 2018, serie 2003-2024 (inegi.org.mx/programas/pibent/2018, datos abiertos) | Control por la recesión de 2008-2009 |

Además, `data/insumos/defunciones/` trae los paneles de homicidios del INEGI ya agregados por entidad y municipio. Con ellos no hace falta descargar los microdatos de defunciones (ver la sección 3).

## Bases que hay que conseguir

### 1. ESRU-EMOVI 2023 (CEEY)

Se distribuye a solicitud y no se puede redistribuir. Sin ella corre sólo la parte del análisis que usa fuentes públicas (ver el README).

1. Entra a ceey.org.mx, sección de la Encuesta ESRU de Movilidad Social en México (ESRU-EMOVI), y llena el formulario de solicitud de la base 2023.
2. Del paquete que envía el CEEY, copia `entrevistado_2023.dta` y `hogar_2023.dta` a `data/raw/emovi/`.

### 2. Llave de municipio de residencia actual (CEEY)

La usa sólo el análisis de migración entre municipios.

1. Pídela al CEEY. Es una base con el folio de la entrevista, la entidad y el municipio de residencia actual.
2. Guárdala como `data/raw/emovi_mun/ESRU_mun_2.dta`.

### 3. Defunciones registradas del INEGI, 1990-2020 (1.9 GB, opcional)

Son públicas, pero pesan demasiado para el repositorio. **No hacen falta para correr el paquete:** sin ellas, el script 04 usa los paneles agregados de `data/insumos/defunciones/`. Descárgalas sólo si quieres reconstruir esos paneles desde el registro original.

1. Entra a la página de Estadísticas de Defunciones Registradas del INEGI (inegi.org.mx/programas/edr), sección *Datos abiertos* o *Microdatos*.
2. Descarga las bases en formato DBF:
   - los paquetes quinquenales 1990-1994, 1995-1999, 2000-2004, 2005-2009, 2010-2014 y 2015-2019;
   - el archivo de 2020.
3. Descomprime todo dentro de `data/raw/defunciones/`, conservando las carpetas. Debe quedar, por ejemplo:
   ```
   data/raw/defunciones/defunciones_generales_base_datos_1990_1994_dbf/defunciones_base_datos_1990_dbf/DEFUN90.dbf
   ...
   data/raw/defunciones/defunciones_base_datos_2020_dbf/defun20.dbf
   ```
4. El script 04 busca todos los archivos `defunXX.dbf` (mayúsculas o minúsculas) dentro de esa carpeta y sus subcarpetas, así que los nombres de las carpetas no importan.
5. Para confirmar la descarga, revisa `output/logs/log_04_defunciones_inegi.txt`: debe dar 11 502 homicidios en 1990 y 8 866 en 2007.

El script 04 guarda un resumen en `data/clean/defunciones_homicidio.rds`. Después de la primera corrida ya no hace falta volver a leer los DBF.

## Observaciones sobre las fuentes

- **Defunciones.** El último año (2020) está incompleto, porque faltan defunciones que se registran después. El análisis usa hasta 2017.
- **SESNSP.** Registra presuntos delitos en averiguaciones previas o carpetas de investigación iniciadas, no víctimas, y el registro fue heterogéneo entre procuradurías. Por eso el diseño principal usa las actas de defunción.
- **PIB estatal.** El archivo trae el PIB en varias unidades. El análisis usa los millones de pesos a precios de 2018.
