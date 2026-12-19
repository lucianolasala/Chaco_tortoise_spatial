# Pipeline de antropización – Chelonoidis chilensis
## Instalación y ejecución (versión adaptada)

1. Descomprimir el ZIP en `./Contents/02_Anthropization/Modelado_Antropizacion/`. Contiene una carpeta `Scripts` y este LEEME. Aceptar la sustitución de los ocho archivos nuevos de la versión anterior; no borrar los scripts históricos.
2. Abrir el .Rproj de Chaco_tortoise_spatial y comprobar `getwd()` (debe devolver la raíz del proyecto).
3. La configuración `00_config.R` ya utiliza las rutas identificadas por Luciano en su inventario. No hay que copiar ni mover los insumos de 01_ENM.
4. Instalar, si faltan, `terra`, `ggplot2`, `scales` (una sola vez: `install.packages(c("terra", "ggplot2", "scales"))`).
5. Reiniciar R y hacer el chequeo previo no destructivo:

```r
scripts <- "./Contents/02_Anthropization/Modelado_Antropizacion/Scripts"
source(file.path(scripts, "00_config.R"), encoding = "UTF-8")
source(file.path(scripts, "00_helpers.R"), encoding = "UTF-8")
check_inputs()
```

El chequeo comprueba existencia de los insumos informados y componentes del shapefile, cuenta los tiles candidatos, revisa grillas, códigos y máscaras de Jenks. No escribe productos del proyecto. No demuestra que estén todos los tiles: comparar la cantidad y nombres con el inventario de origen. Si se conoce el número esperado, configurar `expected_tile_count` en 00_config.R.

La prueba opcional con datos ficticios se ejecuta independientemente, en un directorio temporal y desde la raíz del proyecto:

```r
source(file.path(scripts, "test_sintetico.R"), encoding = "UTF-8")
```

6. Una vez comprobados los insumos, ejecutar:

```r
source("./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/run_all.R",
       encoding = "UTF-8")
```

O desde terminal: `Rscript ./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/run_all.R`.

Por defecto se reconstruye el mosaico de 30 m desde sus tiles. Puede requerir considerable tiempo y espacio libre. Si se verifica que el mosaico existente es el correcto y que no se han modificado los tiles, configurar `rebuild_mosaic = FALSE` para reutilizarlo. **Las salidas derivadas se sobrescriben**; guardar una copia de resultados históricos si interesa compararlos. Los insumos y los cuatro scripts originales no se modifican. No hay que guardar objetos de R ni restaurar .RData. Cada etapa puede ejecutarse independientemente (una vez completadas sus dependencias), por ejemplo con `source(file.path(scripts, "01_MapBiomas_preprocesamiento.R"), encoding = "UTF-8")`. Tras una ejecución fallida, corregir el error y reejecutar esa etapa antes de pasar a las siguientes; no considerar válidas las salidas parciales.

## Insumos imprescindibles (NO los producen estos cuatro scripts)

| Insumo | Ruta relativa |
|---|---|
| Tiles MapBiomas 2023, armonizados en GEE a clases 1:5 | Contents/02_Anthropization/Modelado_Antropizacion/MapBiomas/*.tif |
| Molde de procesamiento continuo | Contents/02_Anthropization/Modelado_Antropizacion/Molde_MapBiomas/continuo.tif |
| Media de MaxEnt de calibración (M) | Contents/01_ENM/04_model_building/final_model_stats/Statistics_E/calibration_mean.tif |
| Ráster clasificado Jenks dentro de M (1 baja, 2 media, 3 alta) | Contents/01_ENM/04_model_building/jenks_model/Jenks_model_M.tif |
| Ecorregiones disueltas de M | Contents/01_ENM/01_data_preparation/Vectors/Ecoregions/Ecoregions_chilensis_diss.shp (+ .shx, .dbf, .prj) |

Jenks_model_M.tif (categórico) y calibration_mean.tif (continuo) son los insumos de idoneidad. Jenks_model_MG.tif y Continuous_mosaic.tif no se utilizan para el análisis restringido a M. No se recalculan los cortes Jenks. Se conserva el molde de procesamiento original; su compatibilidad con el modelo de calibración se verifica antes de procesar.

## Directorios existentes de Modelado_Antropizacion

- MapBiomas: tiles de entrada.
- MapBiomas_Mosaic: mosaico 30 m permanente.
- MapBiomas_1km: fracciones y cobertura de MapBiomas.
- MapBiomas_Diagnostics: diagnósticos del paso 01.
- MapBiomas_processing_tmp: temporales de ejecución.
- Molde_MapBiomas: grilla de referencia.
- Outputs_Antrhop: rásteres y CSV de pasos 02–04 (nombre exacto observado, sin corregir la errata).
- Plots: PNG de figuras y mapas.
- Scripts: ocho archivos R.
- MapBiomas_Anthropization: no se modifica ni se usa (contenido no revisado).

No se crean directorios de resultados en la raíz. El producto alineado se llama únicamente `Outputs_Antrhop/jenks_M.tif`, que ya existía en tu estructura y se regenerará a partir de Jenks_model_M.tif. Se elimina la necesidad del nombre ausente C_chilensis_Jenks_alineado_MapBiomas.tif y no se duplica el ráster. Se conserva sólo un alias CSV para compatibilidad histórica.

## Secuencia de procesamiento

```text
Tiles + molde + vector M
  └── 01_MapBiomas_preprocesamiento
      ├── mosaico permanente
      ├── cobertura y proporciones de las 5 clases
      ├── antropización = agrícola + construido
      └── fraction_M + diagnósticos
             │
Jenks original + modelo de calibración
  └── 02_Cruce_Jenks_MapBiomas
      ├── jenks_M.tif
      └── Tabla_Jenks_MapBiomas2023_original_y_bordes.csv
             │
      03_Antropizacion_Jenks
      ├── cell_km2 y todas las superficies por celda
      ├── tabla por clase Jenks + Total + diagnósticos
      └── 04_Antropizacion_Maxent
          ├── intervalos de 0,05
          ├── umbrales acumulativos
          ├── comparación de totales Jenks vs continuo
          └── tablas, figuras y rásteres 0,85–0,90
```

## Auditoría de archivos originales

- **C_chilensis_Jenks_alineado_MapBiomas.tif**: se lee en Antropizacion_Jenks (línea 18) y Antropizacion_Maxent (línea 34), pero ninguno de los cuatro archivos lo escribe. El nombre aparece como supuesto insumo, no como producto intermedio generado. Cruce_Jenks_MapBiomas usa el Jenks original y recorta los MapBiomas, no guarda ese Jenks alineado. En esta versión el paso 02 genera su equivalente con el nombre existente jenks_M.tif; no se exige el archivo de nombre antiguo.
- **jenks_M**: se calcula como objeto mediante crop de un archivo alineado ya existente; Antropizacion_Jenks lo guarda como jenks_M.tif (línea 259). En esta versión jenks_M.tif es el producto alineado único, generado en 02 y leído en 03.
- **MB2023_coverage.tif, MB2023_prop_anthropized.tif, MB2023_prop_agricultural.tif, MB2023_prop_built.tif, MB2023_fraction_M.tif**: todos se generan explícitamente en MapBiomas_preprocesamiento. El problema puede ser que los directorios de escritura y lectura no coinciden. Se centraliza en cfg$mb_dir.
- **MB2023_mosaic_30m.tif**: producto permanente del mosaico categórico, regenerable con los tiles.
- **MB2023_projected.tif, MB2023_crop.tif, MB2023_valid.tif, MB2023_coverage_raw.tif, binary_*.tif, raw_*.tif, prop_unmasked_*.tif**: temporales explícitos a disco en el paso de preprocesamiento original. No se necesitan como insumos iniciales. Los nuevos temporales tienen carpeta exclusiva por ejecución; se eliminan al terminar salvo error o decisión en configuración. Otros objetos R/SpatRaster pueden estar en RAM o discos temporales administrados por terra (no puede saberse sólo leyendo el código).
- **cell_km2.tif, coverage_M.tif, prop_anthropized_M.tif, area_evaluated_M.tif, area_anthropized_M.tif, area_non_anthropized_M.tif**: el script Jenks original los exporta. El continuo original vuelve a calcular las superficies; ahora las calcula una sola vez el paso 03 y se guardan en doble precisión las áreas.
- **area_agric_M, area_built_M**: objetos de área originalmente no exportados con nombre permanente. Ahora se exportan area_agricultural_M.tif y area_built_M.tif.
- **resultado**: objeto de tabla Jenks usado en el continuo sin cargar el CSV; además, la sesión se borra al iniciar. Se reemplaza la dependencia de RAM por el CSV escrito en 03. Se excluye explícitamente la fila Total al comparar.
- **intervalos**: objeto calculado durante el continuo; no exportado en el original. Se guarda idoneidad_intervalos_005.tif. zona_085_090 y ant_085_090 sí eran exportados como idoneidad_085_090.tif y antropizacion_085_090.tif; ahora se guardan en la ruta de salida central.
- En Jenks, global(prop_ant, ...) hacía referencia a objeto aún no definido y la tabla intentaba sumar Diferencia_km2 antes de crear la columna. Se corrigen. Los totales se hacen una vez y las validaciones se aplican antes de exportar la tabla.
- En Cruce_Jenks_MapBiomas, el primer stop() impedía llegar al mismo bloque de corrección de extensión. Ahora se verifica primero CRS, tamaño y origen de la grilla, se recorta (o se completa con NA únicamente para Jenks si hace falta) y se comprueba la máscara. Si realmente hay desplazamiento o diferencias de máscara, se detiene.
- El valor histórico fijo 18.68517 del gráfico de umbrales de alta idoneidad se sustituye por la proporción calculada con los datos de la ejecución.
- Se conservan las cinco figuras del análisis continuo, ahora guardadas con ggsave(), así como los GeoTIFF del intervalo 0,85–0,90. Las notas de interpretación numérica del script antiguo no se trasladan como resultados de la nueva ejecución.
- Se generan tablas explícitas para bordes de M, comparaciones de umbrales y validación de totales, además de sessionInfo.txt cuando se completa el runner.

## Resumen global de antropización en M

El paso 03 genera también `Outputs_Antrhop/MB2023_anthropization_M_summary.csv`
con las mismas seis filas (métrica, valor) que el CSV histórico, sin depender
de ese archivo ni de MapBiomas_Anthropization.

| Métrica | Definición en este pipeline |
|---|---|
| M_total_km2 | Suma del área real de las celdas completas con idoneidad MaxEnt de calibración no NA (máscara raster M). |
| MapBiomas_valid_km2 | Suma de superficie evaluada: área de celda por cobertura MapBiomas válida, en el mismo dominio. |
| MapBiomas_valid_pct_M | 100 × superficie evaluada / superficie raster M. |
| Anthropized_km2 | Suma de superficie evaluada por proporción antropizada. |
| Anthropized_pct_valid | 100 × superficie antropizada / superficie evaluada. NA si no hay superficie evaluada. |
| Anthropized_observed_pct_M | 100 × superficie antropizada / superficie raster M. |

Los numeradores de superficie evaluada y antropizada son los totales del
análisis Jenks; coinciden por diseño con la comparación de totales del
continuo. Se conserva la precisión numérica completa, sin redondear las
superficies antes de calcular porcentajes. El denominador de M es explícito:
no representa la superficie geométrica exacta del polígono ni la
intersección exacta MapBiomas ∩ M. No se conoce el procedimiento que produjo
el CSV histórico, por lo que la coincidencia numérica no está garantizada y
una diferencia debe investigarse revisando dominio, bordes y denominadores.

## Productos principales

| Etapa | Salidas |
|---|---|
| 01 | MB2023_mosaic_30m.tif, MB2023_zero_pixels.tif; MB2023_coverage.tif, MB2023_prop_{natural,agricultural,built,water,other,anthropized}.tif, MB2023_fraction_M.tif, MB2023_low_coverage_90.tif, MB2023_missing_within_M*.tif, copias *_masked.tif opcionales; CSV y GeoTIFF de diagnóstico. |
| 02 | jenks_M.tif; Tabla_Jenks_MapBiomas2023_original_y_bordes.csv. |
| 03 | MB2023_anthropization_M_summary.csv, anthropization_by_suitability.csv + Antropizacion_Jenks.csv (alias), Antropizacion_Jenks_bordes.csv y Bordes_M_resumen.csv; cell_km2.tif, coverage_M.tif, prop_anthropized_M.tif, area_{evaluated,anthropized,non_anthropized,agricultural,built}_M.tif. |
| 04 | Antropizacion_Maxent_{intervalos,acumulado,umbral_alto,intervalos_altos,umbrales_seleccionados}.csv, Validacion_Jenks_Maxent.csv; fig_01..05 PNG (en Plots), idoneidad_intervalos_005.tif, idoneidad_085_090.tif, antropizacion_085_090.tif y mapas PNG en Plots si hay datos. |

## Decisiones metodológicas y advertencias

- Se conserva la definición de antropización como las categorías agrícola (2) más construida (3). La categoría agua y otras quedan incluidas en la fracción no antropizada, igual que el cálculo original. Esto no implica que toda superficie no antropizada sea hábitat disponible.
- La máscara del modelo de calibración se usa como dominio común de los dos análisis principales y del cruce de bordes. El cruce además exige fraction_M > 0, como originalmente. Si la máscara Jenks no coincide, el código se detiene; no se inventan valores ni se recalculan cortes. Si la clasificación original tiene extensión mayor que el raster de calibración, sólo se analiza la extensión de calibración, por lo que un antiguo cruce que incluyera zonas adicionales puede diferir.
- La cobertura expresa fracción clasificada válida; las proporciones de cada clase son condicionales a esa cobertura. Área evaluada = área real de celda × cobertura; área antropizada = área evaluada × proporción antropizada. Se preserva la metodología original de promedio de indicadores binarios (sin una intersección vectorial exacta). La reproyección de los tiles por vecino más cercano, cuando es necesaria, y el remuestreo por promedio pueden afectar los bordes; la cobertura en el límite externo del mosaico puede estar afectada por solapamiento parcial de la fuente. Se requiere revisar la cobertura y la procedencia de los tiles; un mosaico incompleto no se puede detectar sólo a partir del número de archivos.
- No se multiplica cobertura por fraction_M: el producto de fracciones no representa la intersección espacial de ambas. Los porcentajes del paso 03 y 04 se calculan respecto a superficie *evaluada*. El cruce 02 conserva explícitamente el denominador alternativo de superficie de M (diagnóstico con posible inclusión de superficie fuera de M). missing_within_M es un indicador aproximado del déficit: no mide la intersección real.
- Se utiliza la geometría de MaxEnt de calibración para resumir; se comprueba la geometría y se recorta sin interpolar los productos de 1 km. Se conserva la plantilla original para preprocesamiento. Se mantiene la reproyección categórica original de MapBiomas a resolución fina, sólo si el CRS es distinto.
- Los 20 intervalos de ancho 0,05 cubren [0,1], con el valor 1 incluido en el último. Intervalos sin datos evaluados tienen áreas cero para permitir acumulaciones, pero porcentajes NA (no cero). El antiguo nombre Porcentaje_area_M se cambia a Porcentaje_area_evaluada_total, que describe correctamente su denominador.
- Se detiene la ejecución si la suma de proporciones se desvía más de 1e-4 de 1; no se renormaliza. Se verifican rangos, máscara, clases, y cierres de área. Las tolerancias de área por tabla permiten 1e-4 km² absolutos o una diferencia relativa de 1e-7 (el mayor), para tolerar redondeos de coma flotante.
- No se validó la ejecución real: no están disponibles en este entorno los rásteres, shapefile ni R/terra. Se hizo revisión estática. El archivo test_sintetico.R construye datos ficticios, ejecuta el pipeline en un directorio temporal aislado y comprueba algunos casos (cero sin cobertura, idoneidad 1, intervalos y totales). **La prueba sintética se entrega para correrla localmente; tampoco fue posible ejecutarla aquí.** Ejecutar antes del procesamiento real: `Rscript ./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/test_sintetico.R`.
