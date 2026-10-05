# Proyecto electoral

Este repositorio organiza el procesamiento de resultados electorales históricos de Colombia, su homologación con las fuentes nuevas de 2022 y 2023, la construcción de modelos de clusterización y la generación de bases y gráficas finales.

El flujo activo conserva la lógica de los códigos originales. Los modelos se calculan en `03_model`, los análisis posteriores se realizan en `04_analysis` y todas las gráficas se generan en `05_descriptive`. Ningún script activo lee archivos desde `99_archive`.

## Inicio rápido

Trabaja siempre desde la raíz del repositorio. Para ejecutar el pipeline completo en R:

```r
source("06_main/scr/01_pipeline.R")
```

El maestro ejecuta 24 scripts en el orden correcto, cada uno en un proceso de R independiente. Guarda el estado y las consolas en `06_main/output/01_pipeline/` y se detiene si una etapa falla.

Antes de modificar código, consulta:

- [AGENTS.md](AGENTS.md): reglas generales del proyecto.
- [AGENTS_codigo.md](AGENTS_codigo.md): estilo y estructura interna de los scripts.
- [AGENTS_estructura.md](AGENTS_estructura.md): ubicación, numeración y responsabilidades de cada etapa.

## Dónde encontrar cada cosa

| Necesidad | Ubicación |
|---|---|
| Datos originales y archivos MMV | `01_import_data/input/` |
| Importadores | `01_import_data/scr/` |
| Preparación por cargo | `02_prepare_data/scr/01_*.R` a `09_*.R` |
| Bases limpias y homologadas | `02_prepare_data/output/10_limpieza_consolidada/` |
| PCA, clusterización y validaciones | `03_model/scr/` |
| Objetos finales de los modelos | `03_model/output/<modelo>/objetos_descriptivos.RData` |
| Cruce multicargo | `04_analysis/scr/01_cruce_multicargo_senado_territorial.R` |
| Bases finales para el tablero | `04_analysis/output/02_consolidar_tablero/` |
| Diagnóstico de Senado antes de 2002 | `04_analysis/output/03_auditar_trazabilidad/` |
| Gráficas y tablas descriptivas | `05_descriptive/output/` |
| Maestro y estado de ejecución | `06_main/scr/` y `06_main/output/01_pipeline/` |
| Bitácoras y trazabilidad consolidada | `log/` |
| Versiones anteriores y respaldos | `99_archive/` |

## Mapa del repositorio

```text
00_packages.R
00_setup/
  library/                         biblioteca local de R
01_import_data/
  input/                           fuentes originales y auxiliares
  scr/                             4 scripts de importación
  output/                          datos importados por script
02_prepare_data/
  scr/                             9 preparaciones + limpieza consolidada
  output/                          bases intermedias y homologadas
03_model/
  scr/                             modelos Territorial, Senado y Presidencia
  output/                          objetos y trazabilidad; no contiene gráficas
04_analysis/
  scr/                             multicargo, tablero y auditoría
  output/                          cruces, bases finales y diagnóstico
05_descriptive/
  scr/                             descriptivos de los modelos y del cruce
  output/                          tablas, mapas, paneles y gráficas
06_main/
  scr/01_pipeline.R                maestro reproducible
  output/01_pipeline/              estado y consolas de ejecución
log/                               documentación y trazabilidad
99_archive/                        originales, versiones desplazadas y respaldos
```

Todos los scripts de una etapa viven en `scr/` y escriben en `output/<número_y_nombre_del_script>/`. La numeración vuelve a comenzar en `01` dentro de cada etapa.

## Flujo de datos

```text
01_import_data
      ↓
02_prepare_data
      ↓
03_model
      ↓
04_analysis
      ↓
05_descriptive
```

### 1. Importación

`01_import_data` lee las fuentes históricas, los archivos de vueltas presidenciales y la información geográfica. Los archivos originales permanecen en `input/`; cada importador escribe una copia procesable dentro de su propia carpeta de `output/`.

### 2. Preparación, homologación y limpieza

Los scripts `01` a `09` de `02_prepare_data` mantienen la preparación original por cargo y reconstruyen:

- MMV Nacional 2022 para Senado y Cámara.
- MMV Territorial 2023 para Alcaldía, Gobernación y Asamblea.
- Presidencia 2022 y las vueltas presidenciales históricas.

`10_limpieza_consolidada.R` reúne las reglas comunes: normalización de nombres y apellidos, eliminación de tildes, control de nulos, votos en blanco y no marcados, fechas, DIVIPOLA, duplicados y votos inválidos. Para elecciones presidenciales con dos vueltas conserva únicamente la segunda vuelta.

Sus principales salidas están en `02_prepare_data/output/10_limpieza_consolidada/`:

- `alcaldia.rds`
- `gobernacion.rds`
- `asamblea.rds`
- `camara.rds`
- `senado.rds`
- `presidencia.rds`
- `territorial.rds`
- `esquema_estandar.csv`
- `trazabilidad.csv`
- `excluidos_<paso>.rds`

### 3. Modelos

`03_model` ejecuta una sola vez el PCA, la selección de componentes, la clusterización, el análisis paralelo, la silueta, el codo, Gap Statistic y las validaciones de cada conjunto.

Esta etapa guarda `objetos_descriptivos.RData` y `trazabilidad.csv`. No produce gráficas. Las tablas necesarias para dibujar los diagnósticos quedan dentro de los objetos guardados para que `05_descriptive` pueda utilizarlas sin volver a ajustar los modelos.

### 4. Análisis y resultados finales

`04_analysis` contiene tres procesos:

1. El cruce multicargo carga los modelos guardados de Senado y Territorial, aplica el filtro como una etapa independiente y registra cuántas observaciones elimina.
2. La consolidación del tablero produce las bases finales de Presidencia, Senado, Cámara y Territoriales.
3. La auditoría reúne la trazabilidad y explica la pérdida de registros de Senado antes de 2002.

### 5. Descriptivos y gráficas

`05_descriptive` carga los resultados ya calculados. Aquí se generan los mapas, perfiles, tamaños de clúster, PCA interpretativo, heatmaps, paneles de validación y figuras del cruce multicargo.

Las gráficas se encuentran en:

```text
05_descriptive/output/01_analisis_territorial_final_depurado/graficas/
05_descriptive/output/02_senado_final_depurado_validacion/graficas/
05_descriptive/output/03_presidencia_final_depurado_validacion/graficas/
05_descriptive/output/04_cruce_multicargo_senado_territorial/graficas/
```

## Inventario de scripts activos

```text
01_import_data/scr/
  01_importar_data.R
  02_importar_datos_vueltas_2018.R
  03_importar_datos_vueltas_2022.R
  04_dane_roceta_stone.R

02_prepare_data/scr/
  01_alcaldia.R
  02_gobierno.R
  03_presidencia.R
  04_senado.R
  05_camara.R
  06_limpieza_de_presidencia_2018_2022.R
  07_construccion_2022_senado.R
  08_construccion_2022_camara.R
  09_analisis_territorial_2023_final_2.R
  10_limpieza_consolidada.R

03_model/scr/
  01_analisis_territorial_final_depurado.R
  02_senado_final_depurado_validacion.R
  03_presidencia_final_depurado_validacion.R

04_analysis/scr/
  01_cruce_multicargo_senado_territorial.R
  02_consolidar_tablero.R
  03_auditar_trazabilidad.R

05_descriptive/scr/
  01_analisis_territorial_final_depurado.R
  02_senado_final_depurado_validacion.R
  03_presidencia_final_depurado_validacion.R
  04_cruce_multicargo_senado_territorial.R

06_main/scr/
  01_pipeline.R
```

## Ejecutar una etapa específica

Cada script puede ejecutarse desde la raíz cuando sus dependencias anteriores ya existen. Por ejemplo:

```r
source("03_model/scr/02_senado_final_depurado_validacion.R")
source("05_descriptive/scr/02_senado_final_depurado_validacion.R")
```

El primer comando recalcula el modelo de Senado. El segundo vuelve a generar sus descriptivos y gráficas usando el objeto guardado. Para garantizar el orden completo y regenerar todas las dependencias, utiliza el maestro.

Todo script ejecutable empieza con:

```r
rm(list=ls())
source("00_packages.R")
```

`00_packages.R` instala `pacman` si hace falta, carga los paquetes utilizados y añade `00_setup/library/` a las rutas de bibliotecas. La primera ejecución puede requerir acceso a CRAN para instalar dependencias ausentes.

## Contrato de datos homologado

La base electoral estándar contiene 13 campos:

1. `id_electoral`
2. `tipo_eleccion`
3. `fecha_eleccion`
4. `cod_dpto`
5. `nom_dpto`
6. `cod_mpio`
7. `nom_mpio`
8. `codigo_partido`
9. `primer_apellido`
10. `segundo_apellido`
11. `nombres`
12. `votos`
13. `curules`

El proceso añade `tipo_cargo` para identificar el conjunto y `n_origen` para auditar cuántos registros originales representa una fila consolidada. La homologación completa está documentada en [log/00_esquema_y_homologacion.txt](log/00_esquema_y_homologacion.txt).

## Bases finales para el tablero

Las bases están disponibles como CSV y RDS en `04_analysis/output/02_consolidar_tablero/`:

| Base | Filas | Con cluster | Sin cluster |
|---|---:|---:|---:|
| Presidencia | 79.707 | 79.082 | 625 |
| Senado | 345.560 | 174.994 | 170.566 |
| Cámara | 573.882 | 16.851 | 557.031 |
| Territoriales | 1.112.241 | 43.024 | 1.069.217 |

Cada base contiene exactamente:

```text
Tipo de elección
Departamento
Municipio
Divipola Municipio
Divipola departamento
Apellido
Porcentaje de votación
Votos
Año
Cluster
```

Un valor vacío en `Cluster` indica que la observación no entró en la muestra efectivamente clusterizada. El pipeline no asigna grupos por aproximación.

## Trazabilidad y diagnóstico

La trazabilidad consolidada está en [log/00_trazabilidad_etapas.csv](log/00_trazabilidad_etapas.csv). Registra datos originales, homologación, limpieza, procesamiento, entrada y salida de clusterización, filtro multicargo y resultados finales.

Para conocer por qué se retiró una observación, consulta también los archivos `excluidos_<paso>.rds` de la limpieza. El diagnóstico específico de Senado está en [04_analysis/output/03_auditar_trazabilidad/senado_antes_2002.txt](04_analysis/output/03_auditar_trazabilidad/senado_antes_2002.txt).

No existe una regla que elimine directamente los años anteriores a 2002. La pérdida se concentra en `curules == 1`, votos individuales positivos y, para 1991, el filtro HHI.

Resumen de casos representativos de Senado:

| Año y etapa | Obs. antes | Obs. después | Eliminadas |
|---|---:|---:|---:|
| 1958 — `curules == 1` | 3.564 | 0 | 3.564 |
| 1991 — `curules == 1` | 174.216 | 104.737 | 69.479 |
| 1991 — votos individuales `> 0` | 104.737 | 28 | 104.709 |
| 1991 — HHI mínimo de 0,25 | 28 | 21 | 7 |

Entre 1962 y 1998, salvo 1991, los registros elegidos llegan con voto individual igual a cero y pasan a 0 observaciones en el filtro de votos positivos. Esto responde a la estructura histórica de la fuente, donde parte de la votación está registrada por lista o partido.

## Estado de validación

El maestro vigente contiene 24 llamadas directas. La última corrida integral registrada en [06_main/output/01_pipeline/estado.csv](06_main/output/01_pipeline/estado.csv) corresponde a la arquitectura anterior y terminó con 22 de 22 llamadas en estado `COMPLETO`.

Después de separar modelos y gráficas se verificaron individualmente los tres modelos, el cruce multicargo y los cuatro descriptivos. Los 26 scripts R activos pasan el parseo; `03_model` no contiene PNG ni carpetas de gráficas y `05_descriptive` contiene 215 PNG generados desde los objetos guardados.

## Bitácoras

Para una explicación detallada por etapa:

- [log/01_import_data.txt](log/01_import_data.txt)
- [log/02_prepare_data.txt](log/02_prepare_data.txt)
- [log/03_model.txt](log/03_model.txt)
- [log/04_analysis.txt](log/04_analysis.txt)
- [log/05_descriptive.txt](log/05_descriptive.txt)
- [log/06_main.txt](log/06_main.txt)
- [log/99_archive.txt](log/99_archive.txt)

Los inventarios, comparaciones de scripts, validaciones de rutas y pruebas puntuales también se conservan en `log/`.

## Elementos fuera del flujo activo

Los análisis de Moran, dispersión de Moran, `04 Matrix`, cadenas de Markov, regresiones antiguas y otros experimentos no forman parte de la metodología actual. Sus versiones se conservan en `99_archive/` únicamente como respaldo.

## Resguardos

- `99_archive/00_estado_original/`: archivos recibidos originalmente.
- `99_archive/01_reorganizacion_generada_2026-09-15/`: primera reorganización fragmentada.
- `99_archive/02_antes_descriptivos_2026-09-16/`: estado previo a separar descriptivos.
- `99_archive/03_antes_integracion_requisitos_2026-09-16/`: estado previo a homologación, trazabilidad y tablero activos.
- `99_archive/04_antes_separacion_modelos_graficas_2026-09-16/`: código y gráficas anteriores a separar `03_model` y `05_descriptive`.

Los respaldos no deben utilizarse como entrada del pipeline activo.

