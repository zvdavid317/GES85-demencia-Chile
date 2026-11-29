# Garantía GES de demencias y certificación de las defunciones en Chile, 2013–2025

Código en R y datos procesados para reproducir el estudio **«Garantía GES de demencias y certificación de las defunciones en Chile, 2013–2025»** (*Chile's GES dementia guarantee and the certification of deaths, 2013–2025*), artículo original enviado a *Cuadernos Médico Sociales* (Colegio Médico de Chile), manuscrito N°2598, versión revisada R1.

Autores: Miguel Cisterna Jarpa, David Zúñiga Valenzuela, Darwin Velásquez Mieles, Eduardo Ayala Morillo y José Francisco Chávez Flores. Correspondencia: macjmed@hotmail.com.

## Resumen del estudio

Estudio ecológico de series de tiempo interrumpidas con datos secundarios, públicos y anonimizados. Evalúa si la incorporación del Alzheimer y otras demencias a las Garantías Explícitas en Salud (GES N°85, vigente desde el 1 de octubre de 2019) se asoció con cambios en la **especificidad del registro de demencia** en el certificado de defunción y en la **mortalidad registrada por demencia**. Usa las defunciones de personas de 40 años o más (causa básica, CIE-10), con la diabetes como control principal y el accidente cerebrovascular (ACV) como control secundario.

- **Especificidad del registro** = (G30 + F01 + G31.0 + G31.8) / total de muertes por demencia (F03, G31.1 y G31.9 son demencia no especificada).
- **Modelo**: series mensuales de enero de 2014 a diciembre de 2025, en celdas mes × sexo × grupo quinquenal de edad; tendencia previa, cambio de nivel y de pendiente desde octubre de 2019, pandemia (marzo de 2020 a diciembre de 2022) y estacionalidad (Fourier). Especificidad: regresión logística (OR). Mortalidad: binomial negativa con *offset* de tiempo-persona (IRR). Errores estándar de Driscoll–Kraay.

## Fuentes de datos

| Fuente | Datos | Fecha de descarga |
|---|---|---|
| DEIS, Ministerio de Salud ([datos abiertos](https://deis.minsal.cl/#datosabiertos)) | Defunciones 2013–2025 (2024–2025 preliminares) y egresos hospitalarios | 11-10-2026 |
| INE ([demografía y población](https://www.ine.gob.cl/estadisticas-por-tema/demografia-y-poblacion)) | Estimaciones y proyecciones de población 1992–2070, base 2024 | 11-10-2026 |
| Superintendencia de Salud | Estadística trimestral de casos GES (AUGE), FONASA e Isapre, a diciembre de 2025 | 11-10-2026 |

Los archivos originales no se incluyen por su tamaño. `03_datos/FUENTES_DATOS_ORIGINALES.txt` indica sus enlaces, nombres y dónde guardarlos para re-ejecutar la limpieza (scripts 02 a 04).

## Estructura del repositorio

```
02_codigo/      Scripts en R (y uno en Python para los archivos Word de las tablas)
03_datos/       Bases procesadas (analíticas) y fuentes de los datos originales
04_resultados/  Resultados: tablas, figuras, modelos, controles de calidad y registros
```

### Scripts (`02_codigo/`)

| Script | Qué hace | Salidas |
|---|---|---|
| `00_funciones_cie10.R` | Normaliza y clasifica los códigos CIE-10. Lo cargan los demás. | — |
| `01_inspeccionar_bases.R` | Revisa la estructura de un archivo del DEIS (opcional). | `04_resultados/control_calidad/` |
| `02_poblacion_ges.R` | Población INE ≥40 años, interpolación mensual y casos GES trimestrales. | `03_datos/` |
| `03_defunciones.R` | Limpieza de defunciones y conteos mensuales por causa, sexo y edad. | `03_datos/` |
| `04_egresos.R` | Limpieza de egresos hospitalarios. | `03_datos/` |
| `05_frecuencias_codigos.R` | Frecuencia anual de los códigos CIE-10 y cambios de codificación (2014 y 2018). | `04_resultados/frecuencias_codigos/` |
| `06_indice_especificidad.R` | Especificidad de la demencia y del ACV por año y período (IC de Wilson). | `04_resultados/tasas_indices/` |
| `07_tasas_ajustadas.R` | Tasas ajustadas por edad (método directo, estándar OMS, IC gamma de Fay y Feuer). | `04_resultados/tasas_indices/` |
| `08_series_interrumpidas.R` | **Modelo principal**: series interrumpidas, control con ACV, sensibilidades, contrafactual y diagnóstico de residuos. | `04_resultados/modelos_ITS/` |
| `09_figuras.R` | Figuras de la primera versión enviada. | `04_resultados/figuras/` |
| `10_tablas_finales.R` | Tablas de la primera versión (CSV y XLSX). | `04_resultados/tablas/` |
| `11_analisis_revision.R` | Análisis adicionales: fechas placebo, quiebres estimados, subtipos, estallido social, diabetes y causas bien definidas como controles, contrafactual con tendencia plana. | `04_resultados/revision/` |
| `14_analisis_dictamen.R` | Análisis pedidos por el revisor: contraste con la diabetes en cada sensibilidad, senilidad (R54) en el denominador, tasas de demencia especificada y no especificada, cambios de codificación de la diabetes, datos preliminares y datos de reproducibilidad. | `04_resultados/dictamen/` |
| `15_figuras_r1.R` | **Figuras 1 y 2 de la versión revisada.** | `04_resultados/figuras_r1/` |
| `16_tablas_figuras_r1.py` | **Tablas 1–3 y archivos de figuras de la versión revisada** (Word, formato de la revista), a partir de los CSV. | `04_resultados/tablas_figuras_r1/` |

Los scripts 08, 11, 14 y 15 no modifican el modelo principal: el 11, el 14 y el 15 cargan las funciones del 08 y verifican que reproducen sus estimaciones.

### Bases procesadas (`03_datos/`)

| Archivo | Contenido |
|---|---|
| `defunciones_mensuales_40mas.csv` | Defunciones ≥40 años por mes × grupo de causa × sexo × edad quinquenal (base de los modelos). |
| `series_mensuales_def_2013_2025.csv` | Serie mensual agregada por grupo de causa, con tiempo-persona. |
| `poblacion_mensual_40mas.csv` | Población INE base 2024 interpolada a meses, con tiempo-persona (*offset*). |
| `poblacion_anual_30jun_40mas*.csv` | Población al 30 de junio. |
| `ges85_trimestral.csv` | Casos GES N°85 por trimestre (FONASA, Isapre y total). |
| `egresos_anuales_40mas.csv` | Egresos ≥40 años por año, grupo diagnóstico, edad, sexo y previsión. |
| `defunciones_limpias.rds` | Microdatos limpios y anonimizados de defunciones 2013–2025 (1.508.307 registros). |
| `FUENTES_DATOS_ORIGINALES.txt` | Enlaces y nombres de los archivos originales. |

## Cómo reproducir

Abrir R con la **raíz del repositorio** como directorio de trabajo y una configuración regional UTF-8 (Linux/Mac: `LANG=C.UTF-8` o `es_CL.UTF-8`; R ≥ 4.2 en Windows ya usa UTF-8). Todas las rutas son relativas.

```sh
# A. Limpieza desde los datos originales (requiere 03_datos/brutos/; ver FUENTES_DATOS_ORIGINALES.txt)
Rscript 02_codigo/02_poblacion_ges.R
Rscript 02_codigo/03_defunciones.R
Rscript 02_codigo/04_egresos.R

# B. Análisis desde las bases procesadas incluidas (no requiere datos originales)
Rscript 02_codigo/05_frecuencias_codigos.R
Rscript 02_codigo/06_indice_especificidad.R
Rscript 02_codigo/07_tasas_ajustadas.R
Rscript 02_codigo/08_series_interrumpidas.R
Rscript 02_codigo/10_tablas_finales.R
Rscript 02_codigo/11_analisis_revision.R
Rscript 02_codigo/14_analisis_dictamen.R
Rscript 02_codigo/15_figuras_r1.R
python3 02_codigo/16_tablas_figuras_r1.py    # requiere python-docx
```

Las simulaciones de los contrafactuales usan `set.seed(20191001)` y 2.000 repeticiones. Los scripts 08 y 11 se volvieron a ejecutar en un entorno nuevo el 28-11-2026 y reprodujeron exactamente los resultados guardados.

### Versiones

R 4.3.3. Paquetes: dplyr 1.1.4, tidyr 1.3.1, readr 2.1.5, MASS 7.3-60.0.1, sandwich 3.1.0, lmtest 0.9-40, segmented 2.0-3, strucchange 1.5-3, ggplot2 3.4.4, patchwork 1.2.0, scales 1.3.0, ragg 1.2.7, systemfonts 1.0.5. Para la limpieza (01–04): readxl y data.table. Para los borradores en Word de los scripts 07, 08 y 10: flextable y officer. Python 3 con python-docx 1.2.0 para el script 16.

## Correspondencia con el artículo (versión revisada R1)

| Elemento del artículo | Archivo |
|---|---|
| Tabla 1 | `04_resultados/tablas/Tabla_1.csv` → `04_resultados/tablas_figuras_r1/Tabla_1_GES85_R1.docx` |
| Tabla 2 | `04_resultados/modelos_ITS/sti_efectos_principal_y_sensibilidad.csv`, `sti_efecto_absoluto_ultimo_anio.csv`, `04_resultados/revision/A6_contrafactual_plano.csv`, `04_resultados/dictamen/D1_diabetes_sensibilidad.csv` → `Tabla_2_GES85_R1.docx` |
| Tabla 3 | `04_resultados/dictamen/`, `04_resultados/revision/`, `04_resultados/modelos_ITS/sti_verificaciones_suplemento.csv` → `Tabla_3_GES85_R1.docx` |
| Figuras 1 y 2 | `04_resultados/figuras_r1/` (PDF, PNG 300 ppp, TIFF 600 ppp y datos graficados) |
| Datos de reproducibilidad de Métodos | `04_resultados/dictamen/D6_reproducibilidad.csv` |
| Cambios de codificación de 2014 y 2018 | `04_resultados/frecuencias_codigos/f01_*.csv`, `04_resultados/dictamen/D4_*.csv` |

### Cifras de referencia para verificar una re-ejecución

| Cifra | Valor |
|---|---|
| Muertes por demencia en el período del modelo (2014–2025) | 57.483 |
| Cambio de pendiente de la especificidad, OR por año | 1,08 (1,05–1,11) |
| Tendencia posterior de la especificidad, OR por año | 1,055 (1,040–1,070) |
| Contraste demencia frente a diabetes (cambio de pendiente), razón de OR | 1,039 (0,993–1,087) |
| Diferencia con el valor esperado sin GES en 2025 | +7,9 pp (tendencia extrapolada); +5,0 pp (tendencia plana) |
| Cambio de pendiente de la mortalidad, IRR por año | 1,06 (1,04–1,09) |

## Uso de inteligencia artificial

Los autores usaron Claude (Anthropic) como apoyo en la programación de los análisis. Revisaron y verificaron todo el código y los resultados, y asumen la responsabilidad por ellos.
