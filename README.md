# Proyecto final – Modelación actuarial

## Descripción

Este repositorio contiene el desarrollo y la resolución del proyecto final, siguiendo los lineamientos establecidos en el documento `proyecto final.pdf`.

Se incluyen los códigos en R correspondientes a las secciones A-F de la guía, así como el cálculo adicional de la sección 4, relacionado con el análisis del incremento de la prima anual y su impacto en los resultados de la cartera.

## Estructura del repositorio

```text
.
├── cod/                 # Scripts de R
├── data/                # Datos utilizados en el proyecto
├── .gitignore           # Archivos excluidos del seguimiento de Git
├── Proyecto.Rproj       # Archivo del proyecto de RStudio
├── Reporte.qmd          # Documento fuente del reporte
├── Reporte.pdf          # Reporte final renderizado
└── proyecto final.pdf   # Guía e instrucciones del proyecto
```

## Metodología de trabajo

Los cálculos y procedimientos correspondientes a cada sección se desarrollan mediante scripts independientes de R, almacenados en la carpeta `cod/`.

El documento `Reporte.qmd` integra estos scripts mediante la función `source()`, permitiendo ejecutar los cálculos, generar las tablas y gráficos e incorporar los resultados en un único reporte.

El documento final se genera mediante Quarto, utilizando Typst como formato de salida PDF.

## Requisitos

Para reproducir los resultados se requiere:

- R.
- RStudio (opcional).
- Quarto con soporte para Typst.
- Paquetes de R utilizados en los scripts.

## Reproducción del reporte

1. Clonar o descargar el repositorio.
2. Abrir el archivo `Proyecto.Rproj`.
3. Instalar los paquetes de R necesarios.
4. Renderizar el archivo `Reporte.qmd` desde RStudio o ejecutar el siguiente comando desde la raíz del repositorio:

```bash
quarto render Reporte.qmd
```

## Resultados

El documento [Reporte.pdf](Reporte.pdf) contiene el informe final, incluyendo la metodología, los cálculos, el análisis de resultados, las conclusiones y los anexos correspondientes.