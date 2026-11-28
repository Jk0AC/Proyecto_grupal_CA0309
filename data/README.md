# Datos del proyecto

Esta carpeta contiene los archivos de datos suministrados para el
desarrollo del proyecto final y utilizados como insumos para los
cálculos y proyecciones actuariales.

## Contenido de la carpeta

```text
data/
├── CA0309_Mortalidad_CR2023.csv
└── Población CA-0309.xlsx
```

## Descripción de los archivos

| Archivo | Descripción |
|---|---|
| `CA0309_Mortalidad_CR2023.csv` | Datos de mortalidad de Costa Rica correspondientes al año 2023, clasificados por edad y sexo. |
| `Población CA-0309.xlsx` | Datos de la población suministrada para el desarrollo del proyecto. |

## Procesamiento de los datos

La lectura, limpieza y preparación de los datos se realiza mediante
los scripts de R almacenados en la carpeta [cod/](../cod/).

Los archivos originales se conservan como insumos del proyecto,
con el propósito de facilitar la trazabilidad y reproducibilidad
de los cálculos y resultados presentados en el reporte final.