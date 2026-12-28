# Metaanálisis paso a paso con metafor

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25721398.svg)](https://doi.org/10.5281/zenodo.25721398)

Antonio Hernández-Mendo ([ORCID](https://orcid.org/0000-0002-0002-1325))  
Verónica Morales-Sánchez ([ORCID](https://orcid.org/0000-0001-6943-9896))  
Rafael E. Reigal ([ORCID](https://orcid.org/0000-0001-6689-6936))  
Jairo Rodríguez-Medina ([ORCID](https://orcid.org/0000-0002-6466-5525))

[Castellano](#castellano) | [English](#english)

## Castellano

Aplicación Shiny didáctica que explica, paso a paso, un metaanálisis de generalización de la fiabilidad (alfa de Cronbach) con el paquete [metafor](https://www.metafor-project.org) de R. Muestra qué se hace en cada paso y por qué, el código, el resultado, su interpretación y los errores frecuentes. Está disponible en castellano e inglés.

**Aplicación en línea:** https://obsertools.jairodmed.org/app/metaanalisis

> Los datos de ejemplo son **simulados** y tienen fines didácticos. No son resultados de la literatura y no deben citarse como tales.

### Contenido

| Archivo | Descripción |
|---|---|
| `app.R` | Aplicación completa |
| `script_metaanalisis.R` | Script de R con el análisis del ejemplo, sin la aplicación (incluye los datos) |
| `datos_ejemplo.csv` | Datos de ejemplo en castellano (separador `;`, coma decimal) |
| `example_data.csv` | Los mismos datos en inglés (separador `,`, punto decimal) |
| `Dockerfile` | Para ejecutar la aplicación en un contenedor Docker |
| `CITATION.cff` | Datos para citar la aplicación |
| `LICENSE` | Licencia GPL-3.0 |

### Ejecutarla en tu ordenador

Necesitas R 4.1 o posterior. Instala los paquetes una sola vez:

```r
install.packages(c("shiny", "bslib", "metafor", "readxl"))
```

Después, abre `app.R` en RStudio y pulsa **Run App**, o ejecútala directamente desde GitHub:

```r
shiny::runGitHub("metaanalisis", "jairodmed")
```

Con Docker, desde la carpeta del repositorio, y abriendo después http://localhost:3838:

```bash
docker build -t metaanalisis .
docker run --rm -p 3838:3838 metaanalisis
```

Para abrirla en inglés, usa el selector de idioma o añade `?lang=en` a la dirección.

### Analizar datos propios

En **Usar mis datos** puedes subir un archivo CSV o Excel con una fila por muestra. Los nombres de las columnas se aceptan en los dos idiomas.

| Columna | Obligatoria | Contenido |
|---|---|---|
| `muestra` | Sí | Identificador distinto en cada fila |
| `n` | Sí | Tamaño muestral, sin separador de miles |
| `alfa` | Sí | Alfa de Cronbach, menor que 1 |
| `items` | Sí | Número de ítems |
| `estudio` | No | Estudio de procedencia; necesario para el paso 9 |
| `pais` | No | Se muestra en las etiquetas del gráfico de bosque |
| Otras | No | Posibles moderadores: numéricos, o de texto con 2 a 6 categorías |

Hacen falta al menos 4 muestras, y se recomiendan 10 o más para estudiar moderadores o sesgo de publicación. La aplicación solo analiza coeficientes alfa de Cronbach.

### Métodos

Transformación de Bonett (2002); modelo de efectos aleatorios (REML, DL, PM o ML) con corrección de Knapp-Hartung opcional; intervalos de confianza y de predicción; Q, I² y tau²; metarregresión; prueba de Egger; *trim-and-fill*; análisis *leave-one-out* e influencia, y modelo multinivel.

### Privacidad

En la versión en línea, los archivos subidos se procesan en el servidor que aloja la aplicación. La aplicación no los conserva al terminar la sesión. No subas datos personales. Si prefieres que los datos no salgan de tu ordenador, ejecútala en él.

### Cómo citar

Hernández-Mendo, A., Morales-Sánchez, V., Reigal, R. E. y Rodríguez-Medina, J. (2026). *Metaanálisis paso a paso con metafor* [Software]. Zenodo. https://doi.org/10.5281/zenodo.25721398

Este DOI lleva siempre a la última versión. Para citar una versión concreta, añade su número y usa su propio DOI, que figura en Zenodo.

Cita también el paquete metafor (Viechtbauer, 2010).

### Licencia

Copyright (C) 2026 Antonio Hernández-Mendo, Verónica Morales-Sánchez, Rafael E. Reigal y Jairo Rodríguez-Medina. Código, textos y datos de ejemplo se distribuyen con la licencia [GNU GPL, versión 3](LICENSE), sin ninguna garantía.

---

## English

A teaching Shiny app that explains, step by step, a reliability generalization meta-analysis (Cronbach's alpha) with the R package [metafor](https://www.metafor-project.org). It shows what each step does and why, the code, the result, how to interpret it and common mistakes. It is available in Spanish and English.

**Online app:** https://obsertools.jairodmed.org/app/metaanalisis (choose *English* at the top right)

> The example data are **simulated** for teaching purposes. They are not results from the literature and must not be cited as such.

### Contents

| File | Description |
|---|---|
| `app.R` | The complete app |
| `script_metaanalisis.R` | R script with the example analysis, without the app (data included; comments in Spanish) |
| `datos_ejemplo.csv` | Example data in Spanish (`;` separator, decimal comma) |
| `example_data.csv` | The same data in English (`,` separator, decimal point) |
| `Dockerfile` | To run the app in a Docker container |
| `CITATION.cff` | Citation details for the app |
| `LICENSE` | GPL-3.0 license |

### Run it on your computer

You need R 4.1 or later. Install the packages once:

```r
install.packages(c("shiny", "bslib", "metafor", "readxl"))
```

Then open `app.R` in RStudio and click **Run App**, or run it directly from GitHub:

```r
shiny::runGitHub("metaanalisis", "jairodmed")
```

With Docker, from the repository folder, then opening http://localhost:3838:

```bash
docker build -t metaanalisis .
docker run --rm -p 3838:3838 metaanalisis
```

To open it in English, use the language selector or add `?lang=en` to the address.

### Analyse your own data

Under **Use my data** you can upload a CSV or Excel file with one row per sample. Column names are accepted in either language.

| Column | Required | Content |
|---|---|---|
| `sample` | Yes | Identifier, different in every row |
| `n` | Yes | Sample size, with no thousands separator |
| `alpha` | Yes | Cronbach's alpha, below 1 |
| `items` | Yes | Number of items |
| `study` | No | Study the sample comes from; needed for step 9 |
| `country` | No | Shown in the forest plot labels |
| Others | No | Possible moderators: numeric, or text with 2 to 6 categories |

At least 4 samples are needed, and 10 or more are recommended for studying moderators or publication bias. The app only analyses Cronbach's alpha coefficients.

### Methods

Bonett's (2002) transformation; random-effects model (REML, DL, PM or ML) with an optional Knapp-Hartung correction; confidence and prediction intervals; Q, I² and tau²; meta-regression; Egger's test; trim-and-fill; leave-one-out and influence analyses; and a multilevel model.

### Privacy

In the online version, uploaded files are processed on the server that hosts the app. The app does not keep them after the session ends. Do not upload personal data. If you prefer your data not to leave your computer, run the app locally.

### How to cite

Hernández-Mendo, A., Morales-Sánchez, V., Reigal, R. E., & Rodríguez-Medina, J. (2026). *Metaanálisis paso a paso con metafor* [Meta-analysis step by step with metafor] [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.25721398

This DOI always leads to the latest version. To cite a specific version, add its number and use its own DOI, shown in Zenodo.

Please also cite the metafor package (Viechtbauer, 2010).

### License

Copyright (C) 2026 Antonio Hernández-Mendo, Verónica Morales-Sánchez, Rafael E. Reigal and Jairo Rodríguez-Medina. The code, texts and example data are distributed under the [GNU GPL, version 3](LICENSE), without any warranty.

---

## Referencias / References

- Bonett, D. G. (2002). Sample size requirements for testing and estimating coefficient alpha. *Journal of Educational and Behavioral Statistics, 27*(4), 335-340.
- Viechtbauer, W. (2010). Conducting meta-analyses in R with the metafor package. *Journal of Statistical Software, 36*(3), 1-48. https://doi.org/10.18637/jss.v036.i03

Probada con / Tested with: R 4.3.3, metafor 4.4-0, shiny 1.8.0, bslib 0.6.1.
