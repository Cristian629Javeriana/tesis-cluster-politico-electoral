# Clúster político electoral

Código de la tesis **"Clúster político electoral: una aplicación k-means para las elecciones en Colombia 1958-2023"**, presentada para optar al título de Magíster en Ciencia de Datos de la Pontificia Universidad Javeriana Cali.

- **Autor:** Cristian Camilo Ortega Carmona
- **Director:** Mario Julian Mora Cardona
- **Programa:** Maestría en Ciencia de Datos, Facultad de Ingeniería y Ciencias
- **Año:** 2026

**Tablero interactivo:** [Explorar los resultados en Power BI](https://app.powerbi.com/view?r=eyJrIjoiZGNkOTkwYzEtYjdkZi00MDM0LWE4ZjItMmUxOWVhZWJkNGZiIiwidCI6IjE2YWY2YjQ1LTAwYzUtNGJhMy05ZDRjLThiZmExNmU0MzYwMyIsImMiOjR9)

## De qué trata

La tesis busca responder si existen clústeres de control político locales y departamentales en Colombia. Para ello aplica un método no supervisado a los resultados electorales de alcaldías, gobernaciones, asambleas departamentales, Cámara de Representantes, Senado y Presidencia, usando el primer apellido de los candidatos como unidad de análisis. Los concejos municipales no forman parte del análisis.

El flujo encadena tres técnicas:

1. **Índice de Herfindahl-Hirschman (HHI):** mide qué tan concentrada está la actividad electoral de un apellido en pocos departamentos. Los apellidos con HHI igual o superior a 0,25 pasan al modelamiento.
2. **Análisis de Componentes Principales (PCA):** reduce la matriz apellido por municipio. El número de componentes se define con análisis paralelo.
3. **K-means:** agrupa los apellidos con huellas territoriales similares, con semilla fija (123) y 50 arranques. El número de clústeres se fija con una regla de estabilidad: el mayor k entre 2 y 8 en el que todos los clústeres distintos del núcleo mayoritario alcanzan un índice de Jaccard bootstrap de al menos 0,60 (100 réplicas). La silueta, el codo, el Gap Statistic y NbClust se reportan solo como diagnóstico.

El trabajo sigue la metodología CRISP-DM y produce veinte modelos: seis territoriales (uno por región), siete de Senado y siete de Presidencia (nacional y uno por región).

## Resultados principales

- Se depuraron 8.712.360 registros electorales brutos del período 1958-2023.
- De 2.516 apellidos con al menos una victoria territorial, 1.124 ganan en dos o más tipos de cargo y 785 concentran además su votación en pocos departamentos.
- En el Senado, 154 de los 251 apellidos elegidos tienen votación territorialmente concentrada.
- En las seis regiones se identificaron 30 clústeres territoriales pequeños. El 72 % de sus 103 apellidos ganó una gobernación en la región: sin información sobre cargos ni fechas, el algoritmo reconstruye la sucesión de gobernadores de cada departamento.
- En el Senado del Caribe, siete grupos se anclan cada uno en un departamento distinto (Cesar, Córdoba, Bolívar, La Guajira, Atlántico, Magdalena y Sucre), con una pureza departamental de 1,0 frente a 0,40 esperada por azar (p = 0,0005), pese a que el Senado se elige en circunscripción nacional.
- 21 apellidos pertenecen a la vez a un grupo pequeño territorial y a uno del Senado en su región; diez de ellos están en el Caribe.
- Dos pilotos en el Caribe muestran que los grupos se mantienen cuando la unidad es la persona y no el apellido, y que los partidos nacionales no forman bloques departamentales.

## Mapas

Cada municipio aparece con el color del clúster que predomina en él. El número sobre cada zona remite a la lista de apellidos de la derecha, donde se indica cuántos apellidos tiene el clúster y si es un grupo pequeño, el núcleo mayoritario o un atípico. Son las figuras 5.2, 5.3, 5.4 y 5.6 de la tesis y las genera `05_descriptive`.

### Clústeres territoriales, región Caribe

![Mapa de clústeres territoriales de la región Caribe con sus apellidos dominantes](docs/mapas/territorial_caribe.png)

### Clústeres territoriales, región Pacífico

![Mapa de clústeres territoriales de la región Pacífico con sus apellidos dominantes](docs/mapas/territorial_pacifico.png)

### Clústeres del Senado, región Caribe

![Mapa de clústeres del Senado en la región Caribe con sus apellidos dominantes](docs/mapas/senado_caribe.png)

### Modelo presidencial, nivel nacional

![Mapa nacional del modelo presidencial con los candidatos dominantes](docs/mapas/presidencia_nacional.png)

## Cómo leer los resultados

Los resultados identifican patrones de concentración electoral, no conductas.

- **Apellido no es parentesco.** La coincidencia de un apellido no demuestra vínculo familiar.
- **Clúster no es alianza.** Un clúster agrupa apellidos que ganan o pesan en los mismos municipios y puede reunir casas políticas rivales.
- **No se imputan conductas.** Los resultados no permiten inferir delitos ni irregularidades de persona alguna.

## Estructura del repositorio

```text
00_packages.R                 paquetes y configuración común
00_funciones_correcciones.R   parámetros y funciones comunes de la regla de k y de las pruebas de robustez
cristian.Rproj                proyecto de RStudio
01_import_data/scr/           4 scripts de importación de las fuentes
02_prepare_data/scr/          preparación por cargo y limpieza consolidada
03_model/scr/                 PCA, K-means y validación (territorial, Senado y Presidencia) y pilotos por persona y por partido
04_analysis/scr/              cruce multicargo, bases del tablero, auditoría y pruebas de robustez y validación
05_descriptive/scr/           tablas, mapas, gráficas y competencia normalizada
06_main/scr/                  scripts maestros y registro del entorno y los tiempos de ejecución
07_Tablero/                   archivo de Power BI, mapa base y logo
docs/mapas/                   mapas de la tesis que se muestran en este README
resultados/                   copia de las tablas clave que respaldan las cifras de la tesis
```

Cada etapa escribe sus resultados en una carpeta `output/` propia. Esas carpetas y los datos de entrada no se incluyen completos en el repositorio por su tamaño; se generan al ejecutar el flujo. Una selección de las tablas de salida está en `resultados/` (ver [Tablas de resultados](#tablas-de-resultados)).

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

La carpeta `Concejo` se lee en la importación, pero los concejos no entran en las etapas siguientes.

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

Cada maestro corre los scripts en orden, cada uno en un proceso de R independiente. Guarda el estado y la salida de consola en `06_main/output/` y se detiene si una etapa falla. El flujo completo ejecuta 40 scripts y tarda cerca de 56 minutos en el equipo descrito en la tesis; su último paso, `06_main/scr/03_entorno_y_tiempos.R`, registra el entorno computacional y el tiempo de cada script. Las rutinas aleatorias (K-means, análisis paralelo, bootstrap y permutaciones) usan semillas fijas, de modo que una nueva ejecución reproduce las cifras de la tesis.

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
| `03_model` | Calcula el HHI, el PCA con análisis paralelo y el K-means con k elegido por estabilidad bootstrap, con su validación interna (silueta, Calinski-Harabasz, Davies-Bouldin, Dunn, Gap Statistic, NbClust) y sustantiva (Kruskal-Wallis). Incluye los pilotos del Caribe por persona y por partido. |
| `04_analysis` | Cruza los clústeres del Senado con los territoriales, consolida las bases del tablero, audita la trazabilidad y ejecuta las pruebas de robustez y validación. |
| `05_descriptive` | Genera las tablas, mapas, paneles de validación y gráficas a partir de los modelos ya guardados, además de los indicadores de competencia normalizados por elección. |
| `06_main` | Ejecuta todo lo anterior en orden y registra el entorno y los tiempos de ejecución. |

### Pruebas de robustez y validación

| Script | Qué evalúa |
|---|---|
| `03_model/scr/04_piloto_individuo.R` | Repite el modelo del Caribe con personas identificadas por su nombre completo en lugar de apellidos. |
| `03_model/scr/05_piloto_partido.R` | Repite el modelo del Caribe con partidos y movimientos como unidad. |
| `04_analysis/scr/04_estabilidad_bootstrap.R` | Estabilidad de cada clúster por remuestreo bootstrap (índice de Jaccard). |
| `04_analysis/scr/05_clusters_por_k.R` | Persistencia de los grupos pequeños entre valores de k. |
| `04_analysis/scr/06_linea_base.R` | Comparación con una línea base simple por percentiles de votación. |
| `04_analysis/scr/07_sensibilidad_hhi.R` | Sensibilidad del umbral HHI (0,15, 0,25 y 0,35). |
| `04_analysis/scr/08_correccion_comparaciones_multiples.R` | Corrección de p-valores por comparaciones múltiples (Benjamini-Hochberg). |
| `04_analysis/scr/09_diagnostico_matrices.R` | Varianza explicada por el PCA, esparsidad de las matrices y tipos de cero. |
| `04_analysis/scr/10_construccion_y_homonimia.R` | Cuántas personas distintas hay detrás de cada apellido. |
| `04_analysis/scr/11_evaluacion_por_cluster.R` | Silueta de cada clúster: núcleo mayoritario frente a grupos pequeños. |
| `04_analysis/scr/12_metodos_alternativos.R` | K-means sin PCA, Ward, PAM y distancia de correlación. |
| `04_analysis/scr/13_validacion_externa.R` | Pureza departamental de los clústeres y coincidencia con grupos documentados, con pruebas de permutación. |
| `04_analysis/scr/14_estabilidad_conjunta.R` | Estabilidad bootstrap de la doble pertenencia a grupos territoriales y del Senado. |
| `04_analysis/scr/15_filtro_hhi_regional.R` | HHI calculado a escala regional en lugar de nacional. |
| `05_descriptive/scr/05_competencia_normalizada.R` | Apellidos distintos por cargo ganado y número efectivo de apellidos en cada elección. |

## Tablas de resultados

La carpeta `resultados/` guarda una copia de las tablas que respaldan las cifras y tablas de la tesis, tomadas de la corrida completa del 14 de diciembre de 2026. Cada archivo conserva el nombre con el que lo escribe su script y, donde hace falta, va en una subcarpeta con el nombre de la carpeta de salida de ese script; al ejecutar el flujo se regenera en `output/`. Las tablas son CSV en UTF-8, separados por comas.

| Carpeta | Contenido | Tablas de la tesis |
|---|---|---|
| `01_datos_y_limpieza` | Trazabilidad de la limpieza consolidada y de todo el flujo, y esquema común de columnas. | 3.2, 3.3 y 4.4 |
| `02_territorial` | HHI por apellido, ganadores por cargo, incluidos y excluidos por el filtro HHI, validación, comparación de k, perfiles y apellidos de cada clúster. | 4.1, 4.2, 4.3, 5.2, 5.3, 6.1, 6.2 y B.1 |
| `03_senado` | HHI por apellido, incluidos y excluidos, validación, comparación de k, perfiles y apellidos de cada clúster. | 4.3, 5.4, 5.5, 6.1, 6.2 y B.2 |
| `04_presidencia` | Validación, comparación de k, perfiles y candidatos de cada clúster. | 4.3, 5.6, 6.1 y 6.2 |
| `05_multicargo` | Combinaciones de cargos, multicargo por región y período, cruce Senado-territorial con su estabilidad conjunta y competencia normalizada. | 7.1, 7.2 y E.1 |
| `06_robustez` | Una subcarpeta por script de `04_analysis`, del 04 al 15 (el 14 está en `05_multicargo`): estabilidad, persistencia por k, línea base, sensibilidad HHI, Benjamini-Hochberg, diagnóstico de matrices, homonimia, silueta por clúster, métodos alternativos y validación externa. | 4.5, 4.6, 5.1 y 6.3 a 6.8 |
| `07_pilotos` | Salidas de los pilotos del Caribe por persona y por partido. | 5.8 y 5.9 |
| `08_entorno_y_tiempos` | Entorno computacional, versiones de los paquetes, peso de los insumos y tiempos de ejecución. | 3.4, 3.5 y 3.6 |

Las bases del tablero (`04_analysis/output/02_consolidar_tablero/`) no se incluyen por su tamaño (la de territoriales pesa cerca de 78 MB); se obtienen al ejecutar el flujo.

## Tablero

La carpeta `07_Tablero/` contiene el archivo de Power BI del tablero publicado. Sus ocho páginas presentan la votación municipal por apellido y elección, la concentración territorial, los clústeres territoriales, del Senado y de la Presidencia, el análisis multicargo y una ficha por apellido.

El tablero no recalcula el análisis: lee las bases que produce `04_analysis/scr/02_consolidar_tablero.R`.

## Cómo citar

Ortega Carmona, C. C. (2026). *Clúster político electoral: una aplicación k-means para las elecciones en Colombia 1958-2023* [Tesis de maestría, Pontificia Universidad Javeriana Cali].
