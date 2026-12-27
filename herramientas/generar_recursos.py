#!/usr/bin/env python3
"""Genera las páginas de recursos del sitio a partir de los apéndices del libro.

Uso: python3 herramientas/generar_recursos.py RUTA/partes

Apéndice A -> instalar.Rmd     Apéndice B -> datos.Rmd       Apéndice C -> tablas.Rmd
Apéndice E -> formulario.Rmd   Apéndice F -> glosario.Rmd    Apéndice G -> guia-proyecto.Rmd
Apéndice H -> casos-eticos.Rmd Referencias -> referencias.Rmd
(El apéndice D, respuestas de los ejercicios, queda solo en el libro.)
"""
import re, sys, pathlib

PARTES = pathlib.Path(sys.argv[1])
SALIDA = pathlib.Path(__file__).resolve().parent.parent

DESTINO = {"A": "instalar", "B": "datos", "C": "tablas", "E": "formulario",
           "F": "glosario", "G": "guia-proyecto", "H": "casos-eticos", "Ref": "referencias"}

AVISO_DATOS = """::: {.aviso}
**Cómo obtener el registro de notas.** El archivo `Record_Unificado_anonimo.csv` no se publica en este sitio ni en el repositorio, porque contiene notas reales aunque no tenga identificadores. Los estudiantes del curso lo descargan desde Moodle y lo guardan en la carpeta `data/` del proyecto. Los ejemplos que usan conjuntos de datos de R (`mtcars`, `iris`, `faithful`, etc.) funcionan sin ese archivo.
:::

"""


def secciones(texto):
    """Divide un archivo de apéndices en (clave, título, cuerpo)."""
    setup, partes, actual = [], [], None
    for l in texto.split("\n"):
        m = re.match(r"^# Apéndice ([A-H])\. (.*?) \{-\}\s*$", l)
        r = re.match(r"^# Referencias \{-\}\s*$", l)
        if m or r:
            actual = [m.group(1) if m else "Ref", m.group(2) if m else "Referencias", []]
            partes.append(actual)
        elif actual is None:
            setup.append(l)
        else:
            actual[2].append(l)
    return "\n".join(setup).strip(), partes


def limpiar(cuerpo):
    s = "\n".join(cuerpo)
    s = re.sub(r" \{-\}", "", s)
    s = s.replace('::: {custom-style="Enlapractica"}', "::: {.aviso}")
    s = s.replace('::: {custom-style="Recuadro"}', "::: {.aviso}")
    s = s.replace("(sección A.5)", "(página [Instalar R y usar el repositorio](instalar.html))")
    return s.strip() + "\n"


for archivo in ("apendices_AC.Rmd", "apendices_EH.Rmd"):
    setup, partes = secciones((PARTES / archivo).read_text(encoding="utf-8"))
    setup = setup.replace('if (!exists(".p")) source(if (file.exists("_setup.R")) "_setup.R" else "../_setup.R")\n', "")
    for clave, titulo, cuerpo in partes:
        nombre = DESTINO[clave]
        cab = f'---\ntitle: "{titulo}"\n---\n\n```{{r config-sitio, include=FALSE}}\nsource("_setup.R")\n```\n\n'
        if setup and clave == "B":
            cab += setup + "\n\n" + AVISO_DATOS
        (SALIDA / f"{nombre}.Rmd").write_text(cab + limpiar(cuerpo), encoding="utf-8")
        print(clave, "->", nombre)
