# Clúster político electoral

Código de la tesis **"Clúster político electoral: una aplicación k-means para las elecciones en Colombia 1958-2023"**, presentada para optar al título de Magíster en Ciencia de Datos de la Pontificia Universidad Javeriana Cali.

- **Autor:** Cristian Camilo Ortega Carmona
- **Director:** Mario Julian Mora Cardona
- **Programa:** Maestría en Ciencia de Datos, Facultad de Ingeniería y Ciencias
- **Año:** 2026

**Tablero interactivo:** [Explorar los resultados en Power BI](https://app.powerbi.com/view?r=eyJrIjoiZGNkOTkwYzEtYjdkZi00MDM0LWE4ZjItMmUxOWVhZWJkNGZiIiwidCI6IjE2YWY2YjQ1LTAwYzUtNGJhMy05ZDRjLThiZmExNmU0MzYwMyIsImMiOjR9)

## De qué trata

La tesis busca responder si existen clústeres de control político locales y departamentales en Colombia. Para ello aplica un método no supervisado a los resultados electorales de alcaldías, gobernaciones, asambleas departamentales, Cámara de Representantes, Senado y Presidencia, usando el primer apellido de los candidatos como unidad de análisis.

El flujo encadena tres técnicas:

1. **Índice de Herfindahl-Hirschman (HHI):** mide qué tan concentrada está la actividad electoral de un apellido en pocos departamentos. Los apellidos con HHI igual o superior a 0,25 pasan al modelamiento.
2. **Análisis de Componentes Principales (PCA):** reduce la matriz apellido por municipio. El número de componentes se define con análisis paralelo.
3. **K-means:** agrupa los apellidos con huellas territoriales similares, con semilla fija (123) y 50 arranques.

El trabajo sigue la metodología CRISP-DM y produce veinte modelos: seis territoriales, siete de Senado y siete de Presidencia.

## Resultados principales

- Se depuraron 8.712.360 registros electorales brutos del período 1958-2023.
- De 2.516 apellidos con al menos una victoria territorial, 1.127 ganan en dos o más tipos de cargo y 787 concentran además sus victorias en pocos departamentos.
- En el Senado, 154 de los 251 apellidos elegidos tienen votación territorialmente concentrada.
- Los seis clústeres pequeños del Senado en la región Caribe se anclan cada uno en un departamento distinto, pese a que el Senado se elige en circunscripción nacional.
- Cinco apellidos pertenecen a la vez a un clúster pequeño del Senado y a uno de los cargos territoriales en la misma región, cuatro de ellos en el Caribe.

## Cómo leer los resultados

Los resultados identifican patrones de concentración electoral, no conductas.

- **Apellido no es parentesco.** La coincidencia de un apellido no demuestra vínculo familiar.
- **Clúster no es alianza.** Un clúster agrupa apellidos que ganan o pesan en los mismos municipios y puede reunir casas políticas rivales.
- **No se imputan conductas.** Los resultados no permiten inferir delitos ni irregularidades de persona alguna.

## Estructura del repositorio

```text
00_packages.R            paquetes y configuración común
cristian.Rproj           proyecto de RStudio
01_import_data/scr/      4 scripts de importación de las fuentes
02_prepare_data/scr/     preparación por cargo y limpieza consolidada
03_model/scr/            PCA, K-means y validación: territorial, Senado y Presidencia
04_analysis/scr/         cruce multicargo, bases del tablero y pruebas de robustez
05_descriptive/scr/      tablas, mapas y gráficas
06_main/scr/             scripts maestros que ejecutan todo el flujo
07_Tablero/              archivo de Power BI, mapa base y logo
```

Cada etapa escribe sus resultados en una carpeta `output/` propia. Esas carpetas y los datos de entrada no se incluyen en el repositorio por su tamaño; se generan al ejecutar el flujo.

## Datos de entrada

Los datos provienen del Centro de Estudios en Democracia y Asuntos Electorales (CEDAE) de la Registraduría Nacional del Estado Civil. Los resultados históricos se descargan en su [portal de resultados electorales](https://cedae.datasketch.co/datos-democracia/resultados-electorales/descarga-los-datos/).

Para ejecutar el flujo, los archivos deben ubicarse así:

```text
01_import_data/input/
  historicos/           resultados históricos en subcarpetas: Alcaldia, Asamblea,
                        Camara, Concejo, Gobernación, Presidencia, Senado
  mmv_2022/             MMV_NACIONAL.csv
  mmv_2023/             MMV_2023_NACIONAL.csv
  presidencia_2018/     MMV_NACIONAL_PRESIDENTE_2018_1v.xlsx y _2v.xlsx
  presidencia_2022/     MMV_NACIONAL_PRESIDENTE_2022_1v.csv y _2v.csv
  catalogos/            dane_antiguo_nuevo.csv y catálogos auxiliares
  geografia/            db_sf_mpio.rds (polígonos municipales)
```

## Cómo ejecutarlo

Se requiere R y, de preferencia, RStudio. Abra `cristian.Rproj` para que la carpeta del proyecto sea el directorio de trabajo; todos los scripts usan rutas relativas a la raíz.

Para ejecutar el flujo completo, incluidas las pruebas de robustez:

```r
source("06_main/scr/02_pipeline_robustez.R")
```

Para ejecutar solo la cadena principal, sin robustez:

```r
source("06_main/scr/01_pipeline.R")
```

Cada maestro corre los scripts en orden, cada uno en un proceso de R independiente. Guarda el estado y la salida de consola en `06_main/output/` y se detiene si una etapa falla.

Un script individual también puede ejecutarse desde la raíz, siempre que existan las salidas de las etapas anteriores:

```r
source("03_model/scr/02_senado_final_depurado_validacion.R")
```

### Paquetes

`00_packages.R` instala `pacman` si hace falta y carga los paquetes del proyecto en una biblioteca local (`00_setup/library/`). La primera ejecución necesita conexión a CRAN.

Paquetes usados: data.table, dplyr, tidyr, purrr, tibble, stringr, stringi, readxl, rio, janitor, lubridate, sf, ggplot2, ggrepel, factoextra, patchwork, scales, psych, cluster, fpc, NbClust, clValid y dunn.test.

## Etapas del flujo

| Etapa | Qué hace |
|---|---|
| `01_import_data` | Lee los resultados históricos, las vueltas presidenciales de 2018 y 2022 y el catálogo de códigos DANE. |
| `02_prepare_data` | Prepara cada cargo, reconstruye Senado y Cámara 2022 y los cargos territoriales 2023, y aplica la limpieza común: normalización de apellidos, eliminación de votos no asignados, deduplicación y conservación de la segunda vuelta presidencial. |
| `03_model` | Calcula el HHI, el PCA con análisis paralelo y el K-means, con su validación interna (silueta, Calinski-Harabasz, Davies-Bouldin, Dunn, Gap Statistic, NbClust) y sustantiva (Kruskal-Wallis). |
| `04_analysis` | Cruza los clústeres del Senado con los territoriales, consolida las bases del tablero, audita la trazabilidad y ejecuta las pruebas de robustez. |
| `05_descriptive` | Genera las tablas, mapas, paneles de validación y gráficas a partir de los modelos ya guardados. |
| `06_main` | Ejecuta todo lo anterior en orden. |

### Pruebas de robustez

Están en `04_analysis/scr/`, scripts `04` a `08`:

- Estabilidad de los clústeres por remuestreo bootstrap (índice de Jaccard).
- Persistencia de los grupos pequeños entre valores de k.
- Comparación contra una línea base simple por percentiles de votación.
- Sensibilidad del umbral HHI (0,15 y 0,35).
- Corrección de p-valores por comparaciones múltiples (Benjamini-Hochberg).

## Tablero

La carpeta `07_Tablero/` contiene el archivo de Power BI del tablero publicado. Sus ocho páginas presentan la votación municipal por apellido y elección, la concentración territorial, los clústeres territoriales, del Senado y de la Presidencia, el análisis multicargo y una ficha por apellido.

El tablero no recalcula el análisis: lee las bases que produce `04_analysis/scr/02_consolidar_tablero.R`.

## Cómo citar

Ortega Carmona, C. C. (2026). *Clúster político electoral: una aplicación k-means para las elecciones en Colombia 1958-2023* [Tesis de maestría, Pontificia Universidad Javeriana Cali].
