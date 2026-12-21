# Encuesta Economía Moral

Este repositorio contiene los insumos, el código de procesamiento y la documentación metodológica de la Encuesta Economía Moral, el estudio cuantitativo del proyecto Fondecyt Regular N.º 1160921 "Economía moral de la meritocracia y preferencias redistributivas" (2016-2020). El investigador responsable es Juan Carlos Castillo y los coinvestigadores, Luis Maldonado y Jorge Atria.

La encuesta es online (Qualtrics, panel de Netquest) y tiene dos levantamientos:

1. **Panel 2019-2020 (Estudio 3):** 3 olas entre noviembre de 2019 y marzo de 2020, con un experimento de información sobre pobreza y desigualdad.
2. **Módulo factorial 2020:** 2 olas en septiembre y octubre de 2020. Repite el experimento de información y agrega un experimento de viñetas sobre el impuesto a la renta.

**Cada levantamiento tiene una muestra distinta.** El módulo factorial no volvió a encuestar a los participantes del panel 2019-2020 (solo 93 personas respondieron ambos), y los pilotos previos también usaron muestras propias. Los experimentos deben analizarse con la muestra de su levantamiento.

**[Manual metodológico](https://x0czz.github.io/encuesta-ecomoral/documentacion/docs/)** (se genera con Quarto desde `documentacion/`)

**[Notas complementarias al manual](notas-manual.pdf)**: contexto del proyecto que no es necesario para usar los datos, como el cambio a encuestas online, las enmiendas éticas, los tamaños de muestra buscados y las bases originales de los pilotos (se genera con Quarto desde `notas-manual.qmd`)

## Estructura

```
encuesta-ecomoral/
├── input/
│   ├── data/original/      # Bases exportadas desde Qualtrics (NO se suben: ver abajo)
│   ├── data/private/       # Tabla de correspondencia de identificadores (NO se sube)
│   ├── cuestionarios/      # Cuestionarios en PDF/Word de cada ola
│   ├── bib/                # Referencias del manual
│   └── factorial-vinetas-atributos.csv   # Diseño de las 120 viñetas
├── processing/             # Scripts de R, en el orden en que se corren
├── output/
│   └── data/               # Bases procesadas y anonimizadas (.RData, .dta, .sav)
├── Libro_de_codigos_Encuesta_Economia_Moral.xlsx   # Libro de códigos, una pestaña por base
├── notas-manual.qmd / .pdf   # Notas complementarias al manual
└── documentacion/          # Manual metodológico (libro Quarto)
```

## Cómo reproducir las bases procesadas

1. Copiar las bases originales a `input/data/original/`:
   - `estudio3/Estudio_3_ola1.sav`, `Estudio_3_ola2.sav`, `Estudio_3_ola3.sav`
   - `factorial/factorial_ola1.sav`, `factorial_ola2.sav`
2. Abrir `encuesta-ecomoral.Rproj` y correr, en orden:

| Script | Qué hace |
|---|---|
| `processing/00-ids.R` | Reemplaza el identificador de Netquest por un id anónimo común a ambos levantamientos |
| `processing/e3-01-proc-data.R` | Panel 2019-2020: filtra casos completos, elimina datos personales y crea variables de diseño |
| `processing/e3-02-panel-data.R` | Panel 2019-2020: une las 3 olas en formato ancho y largo |
| `processing/fs-01-proc-data.R` | Módulo factorial: filtra casos completos, elimina datos personales, convierte respuestas de viñetas a números |
| `processing/fs-02-vignettes-long.R` | Módulo factorial: base de viñetas en formato largo con sus atributos |
| `processing/99-codebook.R` | Genera el libro de códigos en Excel, en la raíz del repositorio |

Paquetes de R: `haven`, `dplyr`, `tidyr`, `labelled`, `writexl`. Para el manual: `quarto`, `knitr`, `readxl`, `DT`.

## Datos personales

Las bases originales de Qualtrics contienen la dirección IP, la latitud y longitud de cada encuestado y el identificador de panelista de Netquest (variable `ticket`). Por eso:

- `input/data/original/` e `input/data/private/` están excluidas en `.gitignore`. Además, las bases originales de la factorial pesan más de 100 MB, el límite de GitHub.
- Las bases de `output/data/` no tienen IP, ubicación, correo, ticket ni ResponseId. Sí conservan sexo, tramo de edad, educación, comuna e ingresos; antes de publicarlas.

## Descargas

- [Libro de códigos](Libro_de_codigos_Encuesta_Economia_Moral.xlsx) (una pestaña por base)
- [Atributos de las viñetas](input/factorial-vinetas-atributos.csv)
- [Notas complementarias al manual](notas-manual.pdf) (PDF)
