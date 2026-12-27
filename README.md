# Estadística descriptiva y probabilidad con R

**Bajo el sol y entre los datos** · Sitio de código del libro de texto del curso IS-231 Estadística Descriptiva (edición 2027), de Dodanim Castillo A.

Sitio publicado: <https://dcastillo024.github.io/descriptiva-con-R/>

Libro hermano: [Inferencia estadística con R](https://github.com/dcastillo024/inferencia-con-R) (IS-241).

## Contenido

| Carpeta o archivo | Qué contiene |
| --- | --- |
| `scripts/capNN.R` | El código de cada capítulo (1 a 15) como script, listo para ejecutar en RStudio |
| `R/funciones.R` | Funciones auxiliares del libro: lectura y depuración del registro, formato con coma decimal, paleta, privacidad, medidas descriptivas y probabilidad |
| `descriptiva-con-R.Rproj` | Proyecto de RStudio: ábralo para trabajar con las rutas correctas |
| `data/` | Carpeta vacía: aquí va el registro de notas, que **no** se publica |
| `capNN.Rmd` | Página de código de cada capítulo: bloques de R del libro, en orden, y el desafío de integración |
| `index.Rmd`, `datos.Rmd`, `funciones.Rmd`, `instalar.Rmd`, `tablas.Rmd`, `formulario.Rmd`, `glosario.Rmd`, `guia-proyecto.Rmd`, `casos-eticos.Rmd`, `referencias.Rmd`, `acerca.Rmd` | Demás páginas del sitio |
| `_site.yml`, `estilos.css`, `_footer.html`, `_setup.R` | Configuración y estilo del sitio |
| `herramientas/` | Scripts para regenerar el sitio desde el libro |
| `docs/` | Sitio construido (lo que publica GitHub Pages) |

## Cómo usar el código

1. Descargue el repositorio (botón **Code → Download ZIP**) o clónelo.
2. Abra `descriptiva-con-R.Rproj` en RStudio.
3. Copie el CSV del registro (`Record_Unificado_anonimo.csv`, en Moodle) en `data/`.
4. Abra el script del capítulo (`scripts/capNN.R`) y ejecútelo.

Casi todo el código usa solo R base. El capítulo 7 usa además `fBasics` y `e1071`, y el capítulo 4 muestra un ejemplo con `ggplot2`.

## Datos y privacidad

El registro de notas anonimizado no forma parte del repositorio: contiene notas reales, aunque no tenga identificadores. Los estudiantes lo descargan desde Moodle y lo guardan en `data/`. El archivo `.gitignore` impide subirlo por error. Ninguna tabla ni figura del sitio muestra grupos con menos de cinco casos.

El texto del libro y el solucionario de los desafíos (material del docente) tampoco están en el repositorio.

## Cómo regenerar el sitio

Requisitos: R, los paquetes `rmarkdown`, `knitr`, `fBasics`, `e1071` y `ggplot2`, y el CSV en `data/`.

```bash
# 1. Si cambió el libro, regenerar las páginas de los capítulos y de los recursos
python3 herramientas/generar_paginas.py RUTA/AL/LIBRO/partes
python3 herramientas/generar_recursos.py RUTA/AL/LIBRO/partes
# 2. Construir los scripts y el sitio en docs/
Rscript herramientas/construir.R
```

Después, confirme y suba los cambios (`git add -A && git commit && git push`). GitHub Pages publica automáticamente la carpeta `docs/` de la rama `main`.

**Actualizar desde el navegador, sin Git.** El flujo `.github/workflows/descomprimir.yml` descomprime en la raíz del repositorio cualquier `.zip` que se suba a la raíz (o a la carpeta `_subir/`) y luego lo borra. Para publicar un sitio regenerado sin Git, comprima la carpeta `docs/` (con la ruta `docs/` dentro del ZIP; si pasa de 25 MB, divídalo en varios ZIP), súbalo con **Add file → Upload files** en la página principal del repositorio y espere a que termine la acción en la pestaña **Actions**.

## Publicación en GitHub Pages

En el repositorio: **Settings → Pages → Build and deployment → Source: Deploy from a branch**, rama `main`, carpeta `/docs`.
