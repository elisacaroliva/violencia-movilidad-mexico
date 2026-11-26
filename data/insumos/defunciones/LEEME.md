# Paneles de homicidios del INEGI, 1979-2020

Conteos de defunciones que el INEGI clasifica como presunto homicidio, por año de ocurrencia. Los escribe `scripts/limpieza/04_defunciones_inegi.R` al leer los microdatos de defunciones registradas (DBF, 1990-2020, 1.9 GB).

Se distribuyen con el paquete porque son agregados de una fuente pública. Sin los microdatos, el script 04 parte de estos archivos y el resto del análisis corre igual.

| Archivo | Unidad | Llave |
|---|---|---|
| `homicidios_entidad_ocurrencia.csv` | entidad donde ocurrió | `cve`, `anio` |
| `homicidios_entidad_residencia.csv` | entidad de residencia de la víctima | `cve`, `anio` |
| `homicidios_municipio_ocurrencia.csv` | municipio donde ocurrió (clave INEGI de 5 dígitos) | `cvemun`, `anio` |
| `homicidios_municipio_residencia.csv` | municipio de residencia de la víctima | `cvemun`, `anio` |
| `homicidios_entidad_hombres_15_39.csv` | entidad donde ocurrió; sólo hombres de 15 a 39 años | `cve`, `anio` |
| `homicidios_municipio_hombres_15_39.csv` | municipio donde ocurrió; sólo hombres de 15 a 39 años | `cvemun`, `anio` |

Los años anteriores a 1990 y posteriores a 2020 son defunciones de esos años registradas dentro de 1990-2020, así que están incompletos; el análisis usa 1990-2017. Para cotejar con las cifras publicadas por el INEGI: 11 502 homicidios en 1990 y 8 866 en 2007 (por entidad de ocurrencia).
